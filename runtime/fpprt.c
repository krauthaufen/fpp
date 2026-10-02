/* fpprt implementation over the Whippet gc-api. */
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "gc-api.h"
#include "gc-allocate.h"
#include "gc-barrier.h"
#include "gc-safepoint.h"
#include "gc-ephemeron.h"
#include "gc-event-listener.h"
#include "gc-null-event-listener.h"

#include "fpprt.h"
#include "fpprt-embedder.h"

/* ---- globals ----------------------------------------------------------- */

struct fpprt_type_intern *fpprt_types_ = NULL;
uint32_t fpprt_ntypes_ = 0;
static uint32_t types_cap_ = 0;

_Thread_local struct fpprt_frame *fpprt_top_frame = NULL;
static int fpprt_sp_zero_ = 0;
_Thread_local int *fpprt_sp_flag_ = &fpprt_sp_zero_;

static struct gc_heap *heap_;
static _Thread_local struct gc_mutator *mut_;
static _Thread_local struct gc_mutator_roots roots_;
static struct gc_heap_roots heap_roots_;

/* ---- identity-hash table ----------------------------------------------
 * Buckets of ephemeron chains, keyed by object ADDRESS. Addresses go stale
 * whenever the collector moves objects, so the whole table rehashes in the
 * restarting-mutators window — the world is still stopped, every surviving
 * object sits at its final address, and nothing here allocates. Dead-key
 * ephemerons are dropped during that same walk: the table never pins its
 * keys and never leaks its entries. */
static struct gc_ephemeron **idh_buckets_;
static size_t idh_nbuckets_;
static size_t idh_count_;
static uintptr_t idh_next_ = 0x9e3779b97f4a7c15ull; /* never 0 */

static size_t idh_bucket_of_(uintptr_t addr, size_t nbuckets) {
  uintptr_t h = addr >> 4;
  h ^= h >> 17; h *= 0xed5ad4bb; h ^= h >> 11;
  return (size_t)h & (nbuckets - 1);
}

static void idh_publish_roots_(void) {
  heap_roots_.statics = (uintptr_t *)idh_buckets_;
  heap_roots_.nstatics = idh_nbuckets_;
}

/* rebuild into `nbuckets` buckets from the chains in `old`; entries whose
 * key died are dropped. malloc only — callable with the world stopped. */
static void idh_rebuild_(struct gc_ephemeron **old, size_t nold,
                         size_t nbuckets) {
  struct gc_ephemeron **fresh = calloc(nbuckets, sizeof(*fresh));
  if (!fresh) abort();
  size_t live = 0;
  for (size_t i = 0; i < nold; i++) {
    struct gc_ephemeron *e = old[i] ? gc_ephemeron_chain_head(&old[i]) : NULL;
    while (e) {
      struct gc_ephemeron *next = gc_ephemeron_chain_next(e);
      uintptr_t key = gc_ref_value(gc_ephemeron_key(e));
      if (key) {
        size_t b = idh_bucket_of_(key, nbuckets);
        gc_ephemeron_chain_push(&fresh[b], e);
        live++;
      }
      e = next;
    }
  }
  free(old);
  idh_buckets_ = fresh;
  idh_nbuckets_ = nbuckets;
  idh_count_ = live;
  idh_publish_roots_();
}

static void watch_scan_(void);

#ifdef __wasm__
/* FPPRT_POSTROOT=1: after the world restarts, with every survivor at its FINAL
 * address, no root may still name a moved object.
 *
 * Everything else in this hunt checks values the MUTATOR holds and keeps
 * arriving at "the root slot must be stale", which the earlier checks could not
 * test: `FPPRT_ROOTCHECK` validates a root at the START of a collection, where
 * a pointer to a not-yet-copied object looks perfectly good. The question is
 * whether the slot is UPDATED, and only the far side of the collection can
 * answer it. */
static int postroot_(void) {
  static int v = -1;
  if (v < 0) { const char *s = getenv("FPPRT_POSTROOT"); v = (s && *s == '1'); }
  return v;
}

/* fpprt_types_ / fpprt_ntypes_ come from the embedder header this file
 * already includes; re-declaring them here with a local struct clashed. */

static void postroot_scan_(void) {
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  size_t bad = 0;
  for (size_t r = 0; r < heap_roots_.nranges; r++) {
    uintptr_t *base = (uintptr_t *)heap_roots_.ranges[r].base;
    for (size_t i = 0; i < heap_roots_.ranges[r].n; i++) {
      uintptr_t v = base[i];
      if (!v || (v & 1) || v > lim - sizeof(uintptr_t)) continue;
      uintptr_t h = *(uintptr_t *)v;
      if ((h & 1) && (h >> 1) < fpprt_ntypes_) continue;    /* a live object */
      if (!h || (h & 1) || h > lim - sizeof(uintptr_t)) continue;
      uintptr_t h2 = *(uintptr_t *)h;
      if (!(h2 & 1) || (h2 >> 1) >= fpprt_ntypes_) continue; /* not forwarded */
      if (bad < 8)
        fprintf(stderr,
                "POSTROOT range=%zu slot=%zu at=0x%08x val=0x%08x STILL NAMES 0x%08x\n",
                r, i, (unsigned)(uintptr_t)&base[i], (unsigned)v, (unsigned)h);
      bad++;
    }
  }
  if (bad) fprintf(stderr, "POSTROOT total=%zu\n", bad);
}
#endif

#ifdef __wasm__
/* The post-collection heap audit lives in fpprt-wasm-shim.c, which is the only
 * translation unit that has `fpprt_slot_is_ref` — fpprt.c is also linked into
 * the native and threads builds, where referencing it does not link. Weak, so
 * those builds simply have no auditor. */
extern void fpprt_heap_audit_hook(void) __attribute__((weak));
#endif

static void idh_on_restarting_mutators_(void *data) {
  if (idh_count_)
    idh_rebuild_(idh_buckets_, idh_nbuckets_, idh_nbuckets_);
  watch_scan_();
#ifdef __wasm__
  if (postroot_()) postroot_scan_();
  if (fpprt_heap_audit_hook) fpprt_heap_audit_hook();
#endif
}

/* WEAK: defined in fpprt-wasm-shim.c only. This file is linked into the
 * native and threads builds too, where an unguarded reference does not
 * link — the same mistake the heap auditor made. */
uint32_t fpprt_dbg_mask_(void) __attribute__((weak));
static int gc_log_ = -1;
/* How many ODD (tagged-scalar) words has the tagged object walk actually met,
 * against how many pointers? The scanned form exists to carry a tagged scalar;
 * if one never turns up, the form is carrying nothing. Reported with
 * FPP_GC_LOG=1 at every collection. */
uint64_t fpprt_tagged_seen_ = 0;
uint64_t fpprt_badfield_ = 0;
uint64_t fpprt_tagged_ptr_ = 0;

static unsigned gc_count_ = 0;
static void log_prepare_gc_(void *data, enum gc_collection_kind kind,
                            uint64_t counter) {
  if (gc_log_ < 0) {
    const char *e = getenv("FPP_GC_LOG");
    gc_log_ = e && e[0] == '1';
    /* the host-settable mask, for browsers where getenv is dead */
    if (!gc_log_ && fpprt_dbg_mask_ && (fpprt_dbg_mask_() & 8u)) gc_log_ = 1;
  }
  gc_count_++;
  if (gc_log_)
    fprintf(stderr, "[gc %u allocated=%llu MB tagged-words-met=%llu ptr-words=%llu]\n",
            gc_count_, (unsigned long long)(counter >> 20),
            (unsigned long long)fpprt_tagged_seen_,
            (unsigned long long)fpprt_tagged_ptr_);
  if (fpprt_badfield_)
    fprintf(stderr, "[gc %u BADFIELDS=%llu]\n", gc_count_,
            (unsigned long long)fpprt_badfield_);
}
#ifdef FPP_GC_CENSUS
size_t fpprt_census_[4096];
#endif

static void log_live_(void *data, size_t size) {
#ifdef FPP_GC_CENSUS
  if (gc_log_ > 0 && (gc_count_ & 0xf) == 0) {
    for (int r = 0; r < 5; r++) {
      size_t best = 0; uint32_t bi = 0;
      for (uint32_t i = 0; i < 4096; i++)
        if (fpprt_census_[i] > best) { best = fpprt_census_[i]; bi = i; }
      if (!best) break;
      fprintf(stderr, "  [census %s tid=%u %zu MB]\n",
              fpprt_type_name(bi), bi, best >> 20);
      fpprt_census_[bi] = 0;
    }
    memset(fpprt_census_, 0, sizeof fpprt_census_);
  } else
    memset(fpprt_census_, 0, sizeof fpprt_census_);
#endif
  if (gc_log_ > 0 && (gc_count_ & 0xf) == 0) {
    size_t nframes = 0, nslots = 0;
    for (struct fpprt_frame *fr = fpprt_top_frame; fr; fr = fr->prev) {
      nframes++;
      nslots += fr->nslots;
    }
    fprintf(stderr, "[gc %u live=%zu MB idh=%zu frames=%zu slots=%zu]\n",
            gc_count_, size >> 20, idh_count_, nframes, nslots);
  }
}

#define FPPRT_EVENT_LISTENER                                   \
  ((struct gc_event_listener) {                                \
    gc_null_event_listener_init,                               \
    gc_null_event_listener_requesting_stop,                    \
    gc_null_event_listener_waiting_for_stop,                   \
    gc_null_event_listener_mutators_stopped,                   \
    log_prepare_gc_,                                           \
    gc_null_event_listener_roots_traced,                       \
    gc_null_event_listener_heap_traced,                        \
    gc_null_event_listener_ephemerons_traced,                  \
    gc_null_event_listener_finalizers_traced,                  \
    idh_on_restarting_mutators_,                               \
    gc_null_event_listener_mutator_added,                      \
    gc_null_event_listener_mutator_cause_gc,                   \
    gc_null_event_listener_mutator_stopping,                   \
    gc_null_event_listener_mutator_stopped,                    \
    gc_null_event_listener_mutator_restarted,                  \
    gc_null_event_listener_mutator_removed,                    \
    gc_null_event_listener_heap_resized,                       \
    log_live_,                                                 \
  })

/* ---- types ------------------------------------------------------------- */

void fpprt_register_type(uint32_t tid, struct fpprt_type t) {
  if (tid >= types_cap_) {
    uint32_t cap = types_cap_ ? types_cap_ : 64;
    while (tid >= cap) cap *= 2;
    fpprt_types_ = realloc(fpprt_types_, cap * sizeof(*fpprt_types_));
    memset(fpprt_types_ + types_cap_, 0,
           (cap - types_cap_) * sizeof(*fpprt_types_));
    types_cap_ = cap;
  }
  fpprt_types_[tid] = (struct fpprt_type_intern){
    t.size, t.kind, t.nrefs, t.refoffs, t.name
  };
  if (tid >= fpprt_ntypes_) fpprt_ntypes_ = tid + 1;
}

const char *fpprt_type_name(uint32_t tid) {
  if (tid < fpprt_ntypes_ && fpprt_types_[tid].name) return fpprt_types_[tid].name;
  return "?";
}

/* ---- lifecycle --------------------------------------------------------- */

void fpprt_liveprobe_(void);

void fpprt_init(const struct fpprt_opts *opts) {
  size_t heap_bytes = (opts && opts->heap_bytes) ? opts->heap_bytes
                                                 : 16 * 1024 * 1024;
  { const char *h=getenv("FPPRT_HEAP_MB"); if(h) heap_bytes=(size_t)atoi(h)*1024*1024; }
  struct gc_options *o = gc_allocate_options();
  { const char *fx=getenv("FPPRT_HEAP_FIXED");
    const char *pol=getenv("FPPRT_HEAP_POLICY");
    int policy = fx ? GC_HEAP_SIZE_FIXED : GC_HEAP_SIZE_GROWABLE;
    if (pol && !strcmp(pol,"adaptive")) policy = GC_HEAP_SIZE_ADAPTIVE;
    else if (pol && !strcmp(pol,"growable")) policy = GC_HEAP_SIZE_GROWABLE;
    else if (pol && !strcmp(pol,"fixed")) policy = GC_HEAP_SIZE_FIXED;
    gc_options_set_int(o, GC_OPTION_HEAP_SIZE_POLICY, policy); }
  /* The growable sizer targets live + sqrt(live)*sqrt(threshold/2), so the
     threshold sets how much headroom a program gets above its LIVE data. The
     Whippet default of 60 MB gives an 11 MB-live program a ~30 MB heap, and a
     program allocating hundreds of MB of short-lived garbage then collects
     ~50 times, tracing the live set each time: on the avl benchmark that was
     26% of all cycles, and raising it here cut the run from 4.3 s to 3.0 s.
     Costs nothing in RSS for a small program — the target scales with live
     data, and a hello-world's heap is unchanged. */
  { const char *t=getenv("FPPRT_HEAP_THRESHOLD_MB");
    gc_options_set_size(o, GC_OPTION_HEAP_DOUBLE_THRESHOLD,
                        (size_t)(t ? atoi(t) : 1024)*1024*1024); }
  { const char *x=getenv("FPPRT_HEAP_EXPANSIVENESS");
    if (x) gc_options_set_double(o, GC_OPTION_HEAP_EXPANSIVENESS, atof(x)); }
  gc_options_set_size(o, GC_OPTION_HEAP_SIZE, heap_bytes);
  if (opts && opts->max_heap_bytes)
    gc_options_set_size(o, GC_OPTION_MAXIMUM_HEAP_SIZE, opts->max_heap_bytes);
  if (opts && opts->parallelism)
    gc_options_set_int(o, GC_OPTION_PARALLELISM, opts->parallelism);
  if (!gc_init(o, gc_empty_stack_addr(), &heap_, &mut_,
               FPPRT_EVENT_LISTENER, NULL)) {
    fprintf(stderr, "fpprt: gc_init failed\n");
    abort();
  }
  roots_.top = (struct fpprt_frame_intern **)&fpprt_top_frame;
  gc_mutator_set_roots(mut_, &roots_);
  if (gc_cooperative_safepoint_kind() != GC_COOPERATIVE_SAFEPOINT_NONE)
    fpprt_sp_flag_ = gc_safepoint_flag_loc(mut_);
  idh_buckets_ = calloc(64, sizeof(*idh_buckets_));
  if (!idh_buckets_) abort();
  idh_nbuckets_ = 64;
  idh_publish_roots_();
  gc_heap_set_roots(heap_, &heap_roots_);

  /* the runtime's own types */
  fpprt_register_type(FPPRT_TID_EPHEMERON, (struct fpprt_type){
    0, FPPRT_KIND_EPHEMERON, 0, NULL, "$ephemeron" });
  fpprt_register_type(FPPRT_TID_REF_ARRAY, (struct fpprt_type){
    0, FPPRT_KIND_REF_ARRAY, 0, NULL, "$refarray" });
  fpprt_register_type(FPPRT_TID_HASHBOX, (struct fpprt_type){
    sizeof(uintptr_t), FPPRT_KIND_SCALAR_ARRAY, 0, NULL, "$hashbox" });
  fpprt_liveprobe_();
}

/* ---- allocation -------------------------------------------------------- */

fpprt_ref fpprt_alloc(uint32_t tid) {
  struct fpprt_type_intern *t = &fpprt_types_[tid];
  /* gc_allocate zeroes; the tag makes the object scannable, so it must be
   * written before any later allocation can trigger a collection */
  void *obj = gc_allocate(mut_, t->size, GC_ALLOCATION_TAGGED);
  ((uintptr_t *)obj)[0] = ((uintptr_t)tid << 1) | 1;
  return (fpprt_ref)obj;
}

fpprt_ref fpprt_alloc_array(uint32_t tid, size_t len) {
  struct fpprt_type_intern *t = &fpprt_types_[tid];
  size_t bytes = t->kind == FPPRT_KIND_REF_ARRAY
    ? 2 * sizeof(uintptr_t) + len * sizeof(uintptr_t)
    : fpprt_align_(2 * sizeof(uintptr_t) + len * (size_t)t->size);
  void *obj = gc_allocate(mut_, bytes, GC_ALLOCATION_TAGGED);
  ((uintptr_t *)obj)[0] = ((uintptr_t)tid << 1) | 1;
  ((uintptr_t *)obj)[1] = len;
  return (fpprt_ref)obj;
}

/* ---- inline allocation ---------------------------------------------------
 * The mutator emits the bump-pointer fast path itself rather than calling in
 * for every object: load hp, add the (compile-time) size, compare against the
 * limit, write the alloc-table byte and the header. These expose WHERE hp and
 * limit live.
 *
 * When the collector's parameters are not the ones the mutator bakes in
 * (granule 16, 4 MB alloc-table alignment, patterns 1/32, hp/limit at +0/+4),
 * the addresses point at a pair of words holding hp = 0x7ffffff0, limit = 0
 * instead: `hp + size > limit` is then always true and every allocation takes
 * the ordinary call. No flag for the mutator to test, and no way to run the
 * fast path against a collector it does not match. */
static uintptr_t fpprt_no_inline_[2] = { (uintptr_t)0x7ffffff0u, 0 };

/* does the collector keep an ALLOCATION TABLE the inline path must write?
 * mmc does (one byte per granule, begin/end patterns); semi does not. */
int fpprt_inline_table(void) {
  return gc_allocator_alloc_table_alignment() == (4u << 20);
}

static int fpprt_inline_ok_(void) {
#ifndef __wasm__
  /* NATIVELY a table-less bump allocator (semi) takes the fast path too: the
   * emitted code guards its table writes on fpprt_inline_table(), and semi
   * hands out zeroed memory (it clears the space after each collection).
   * The wasm reactor's code writes the table unconditionally, so there this
   * stays mmc-only. */
  if (gc_inline_allocator_kind(GC_ALLOCATION_TAGGED) == GC_INLINE_ALLOCATOR_BUMP_POINTER
      && gc_allocator_alloc_table_alignment() == 0
      && 16 % gc_allocator_small_granule_size() == 0
      && gc_allocator_large_threshold() >= 8192
      && gc_allocator_allocation_pointer_offset() == 0
      && gc_allocator_allocation_limit_offset() == sizeof(uintptr_t))
    return 1;
#endif
  return gc_inline_allocator_kind(GC_ALLOCATION_TAGGED) == GC_INLINE_ALLOCATOR_BUMP_POINTER
      && gc_allocator_small_granule_size() == 16
      && gc_allocator_large_threshold() >= 8192
      && gc_allocator_alloc_table_alignment() == (4u << 20)
      && gc_allocator_alloc_table_begin_pattern(GC_ALLOCATION_TAGGED) == 1
      && gc_allocator_alloc_table_end_pattern() == 32
      && gc_allocator_allocation_pointer_offset() == 0
      && gc_allocator_allocation_limit_offset() == sizeof(uintptr_t);
}

/* POINTER-WIDTH, not uint32_t. On wasm32 these are the same thing, and that
 * is why it went unnoticed; on a 64-bit native target the cast TRUNCATED the
 * address and compiled code then dereferenced the low half of a pointer. */
uintptr_t fpprt_inline_hp_addr(void) {
  if (!fpprt_inline_ok_()) return (uintptr_t)&fpprt_no_inline_[0];
  return (uintptr_t)mut_ + gc_allocator_allocation_pointer_offset();
}

uintptr_t fpprt_inline_limit_addr(void) {
  if (!fpprt_inline_ok_()) return (uintptr_t)&fpprt_no_inline_[1];
  return (uintptr_t)mut_ + gc_allocator_allocation_limit_offset();
}

/* COULD `v` BE A HEAP OBJECT? The generic structural walkers are unwitnessed,
 * so a uniform word reaching them may be a RAW scalar — an ordinary integer
 * that must never be dereferenced. On wasm the walkers bound it by linear
 * memory; natively there is no such bound, so ask the collector, which owns
 * the only authoritative answer. Word alignment rejects most raw ints before
 * the call. */
extern int gc_dbg_live(struct gc_heap *heap, struct gc_ref ref)
    __attribute__((weak));
int fpprt_maybe_object(uintptr_t v) {
  if (!v || (v & (sizeof(uintptr_t) - 1))) return 0;
  /* SEMI: `gc_heap_contains` is the TRACING predicate — from-space only — and
   * during mutation the live objects are in to-space, so it answers no for
   * every real object. `gc_dbg_live` checks both regions plus the large-object
   * space, which is the question being asked here. mmc has no such split, so
   * its `gc_heap_contains` is already the whole-space test. */
  if (gc_dbg_live) return gc_dbg_live(heap_, gc_ref(v));
  return gc_heap_contains(heap_, gc_ref(v));
}

/* ---- writes ------------------------------------------------------------ */

/* DEBUG (FPP_CONSCHECK builds): is `p` a plausible live value right now —
 * null, a tagged scalar, or a pointer inside the CURRENT allocation space?
 * A pointer left stale by a collection fails this the moment it is used.
 * The probe exists only in semi.c — WEAK, so pcc/mmc still link (the check
 * degrades to "always live" there). */
int fpprt_dbg_live(uint32_t p) {
  if (!p || (p & 1)) return 1;
  if (!gc_dbg_live) {
    /* THE CHECK IS DEAD AND SAYS SO. This degraded to "always live" for
     * however long nothing defined gc_dbg_live, and a FPP_CONSCHECK build
     * then validated nothing while reporting a clean run. Silence is the one
     * answer a checking mode must never give. */
    static int warned = 0;
    if (!warned) {
      warned = 1;
      fprintf(stderr, "fpprt: FPP_CONSCHECK is INERT — no gc_dbg_live in this "
                      "collector; use the semi reactor\n");
    }
    return 1;
  }
  return gc_dbg_live(heap_, gc_ref((uintptr_t)p));
}

/* FPPRT_LIVEPROBE=1: does the FPP_CONSCHECK probe actually reject a raw
 * scalar? A checking mode that answers "fine" to everything is worse than no
 * checking mode, because it is READ as evidence. */
void fpprt_liveprobe_(void) {
  if (!getenv("FPPRT_LIVEPROBE")) return;
  fprintf(stderr, "LIVEPROBE gc_dbg_live=%p live(100)=%d live(0)=%d\n",
          (void *)gc_dbg_live, fpprt_dbg_live(100), fpprt_dbg_live(0));
}

void fpprt_write_ref(fpprt_ref o, uint32_t byteoff, fpprt_ref v) {
  fpprt_ref *loc = (fpprt_ref *)((char *)o + byteoff);
  uintptr_t tag = *(uintptr_t *)o;
  size_t sz = fpprt_object_size_(tag, (void *)o);
  gc_write_barrier(mut_, gc_ref((uintptr_t)o), sz,
                   gc_edge(loc), gc_ref((uintptr_t)v));
  *loc = v;
}

/* ---- weak references --------------------------------------------------- */

fpprt_ref fpprt_weak_new(fpprt_ref target) {
  FPPRT_FRAME(f, 1);
  f_slots[0] = target;
  struct gc_ephemeron *e = gc_allocate_ephemeron(mut_);
  ((struct fpprt_header *)e)->tag = ((uintptr_t)FPPRT_TID_EPHEMERON << 1) | 1;
  gc_ephemeron_init(mut_, e, gc_ref((uintptr_t)f_slots[0]),
                    gc_ref((uintptr_t)f_slots[0]));
  FPPRT_LEAVE(f);
  return (fpprt_ref)e;
}

fpprt_ref fpprt_weak_get(fpprt_ref weak) {
  return (fpprt_ref)gc_ref_value(
      gc_ephemeron_value((struct gc_ephemeron *)weak));
}

fpprt_ref fpprt_eph_new(fpprt_ref key, fpprt_ref value) {
  FPPRT_FRAME(f, 2);
  f_slots[0] = key;
  f_slots[1] = value;
  struct gc_ephemeron *e = gc_allocate_ephemeron(mut_);
  ((struct fpprt_header *)e)->tag = ((uintptr_t)FPPRT_TID_EPHEMERON << 1) | 1;
  gc_ephemeron_init(mut_, e, gc_ref((uintptr_t)f_slots[0]),
                    gc_ref((uintptr_t)f_slots[1]));
  FPPRT_LEAVE(f);
  return (fpprt_ref)e;
}

fpprt_ref fpprt_eph_key(fpprt_ref e) {
  return (fpprt_ref)gc_ref_value(
      gc_ephemeron_key((struct gc_ephemeron *)e));
}

fpprt_ref fpprt_eph_value(fpprt_ref e) {
  return (fpprt_ref)gc_ref_value(
      gc_ephemeron_value((struct gc_ephemeron *)e));
}

/* ---- deterministic cleanup (watch table) --------------------------------
 * Entries pair a weak edge to the watched object (an ephemeron with
 * key = value = obj, the fpprt_weak_new shape) with a (tag, kind). The
 * ephemeron POINTERS live in calloc'd chunks registered as static root
 * ranges — strongly rooting the ephemeron objects themselves (their keys
 * stay weak), and letting the collector update the slots when they move.
 * The death scan runs in the restarting-mutators window beside the idhash
 * rehash: world stopped, survivors at final addresses, dead keys read 0.
 * It only QUEUES tags; cleanup runs when the mutator (or the host glue)
 * drains — so no user code ever runs inside a collection. */

#define FPPRT_WATCH_CHUNK 512
#define FPPRT_WATCH_KINDS 2

static fpprt_ref *watch_chunks_[1024];
static size_t watch_nchunks_ = 0;
/* THE TAG IS AN ADDRESS. The cleanup queue carries a callback SLOT, which
 * is a pointer — 32 bits on wasm32 and not on a 64-bit target, where a
 * uint32_t tag truncated it and the drain invoked a closure read out of
 * the low half of a pointer. */
static struct { uintptr_t tag; uint32_t kind; } *watch_meta_ = NULL;
static size_t watch_n_ = 0, watch_cap_ = 0;
static pthread_mutex_t watch_lock_ = PTHREAD_MUTEX_INITIALIZER;

static struct { uintptr_t *tags; size_t n, cap, drained; } deadq_[FPPRT_WATCH_KINDS];

static fpprt_ref *watch_slot_(size_t i) {
  return &watch_chunks_[i / FPPRT_WATCH_CHUNK][i % FPPRT_WATCH_CHUNK];
}

void fpprt_watch(fpprt_ref o, uintptr_t tag, uint32_t kind) {
  if (kind >= FPPRT_WATCH_KINDS) abort();
  /* the ephemeron allocation can collect — never under the lock, and the
   * watched object rides a frame across it (idhash's discipline) */
  FPPRT_FRAME(f, 1);
  f_slots[0] = o;
  struct gc_ephemeron *e = gc_allocate_ephemeron(mut_);
  ((struct fpprt_header *)e)->tag = ((uintptr_t)FPPRT_TID_EPHEMERON << 1) | 1;
  gc_ephemeron_init(mut_, e, gc_ref((uintptr_t)f_slots[0]),
                    gc_ref((uintptr_t)f_slots[0]));
  pthread_mutex_lock(&watch_lock_);
  if (watch_n_ == watch_cap_) {
    size_t c = watch_nchunks_;
    if (c == sizeof(watch_chunks_) / sizeof(*watch_chunks_)) abort();
    watch_chunks_[c] = calloc(FPPRT_WATCH_CHUNK, sizeof(fpprt_ref));
    if (!watch_chunks_[c]) abort();
    fpprt_add_static_roots(watch_chunks_[c], FPPRT_WATCH_CHUNK);
    watch_nchunks_ = c + 1;
    watch_cap_ += FPPRT_WATCH_CHUNK;
    watch_meta_ = realloc(watch_meta_, watch_cap_ * sizeof(*watch_meta_));
    if (!watch_meta_) abort();
  }
  *watch_slot_(watch_n_) = (fpprt_ref)e;
  watch_meta_[watch_n_].tag = tag;
  watch_meta_[watch_n_].kind = kind;
  watch_n_++;
  pthread_mutex_unlock(&watch_lock_);
  FPPRT_LEAVE(f);
}

/* world stopped: queue the tags of entries whose key died, compact the
 * rest in place (registration order is preserved across collections) */
static void watch_scan_(void) {
  size_t w = 0;
  for (size_t i = 0; i < watch_n_; i++) {
    struct gc_ephemeron *e = (struct gc_ephemeron *)*watch_slot_(i);
    if (gc_ref_value(gc_ephemeron_key(e))) {
      *watch_slot_(w) = (fpprt_ref)e;
      watch_meta_[w] = watch_meta_[i];
      w++;
    } else {
      uint32_t k = watch_meta_[i].kind;
      if (deadq_[k].n == deadq_[k].cap) {
        deadq_[k].cap = deadq_[k].cap ? deadq_[k].cap * 2 : 64;
        deadq_[k].tags = realloc(deadq_[k].tags,
                                 deadq_[k].cap * sizeof(*deadq_[k].tags));
        if (!deadq_[k].tags) abort();
      }
      deadq_[k].tags[deadq_[k].n++] = watch_meta_[i].tag;
    }
  }
  for (size_t i = w; i < watch_n_; i++) *watch_slot_(i) = 0;
  watch_n_ = w;
}

uintptr_t fpprt_drain1(uint32_t kind) {
  if (kind >= FPPRT_WATCH_KINDS) return 0;
  pthread_mutex_lock(&watch_lock_);
  uintptr_t tag = 0;
  if (deadq_[kind].drained < deadq_[kind].n)
    tag = deadq_[kind].tags[deadq_[kind].drained++];
  if (deadq_[kind].drained == deadq_[kind].n)
    deadq_[kind].drained = deadq_[kind].n = 0;
  pthread_mutex_unlock(&watch_lock_);
  return tag;
}

/* the shim's post-collection auditor needs the mutator (for the heap) and the
 * embedder's size function; neither is otherwise visible outside this file */
struct gc_mutator *fpprt_mutator_(void) { return mut_; }
size_t fpprt_object_size_pub_(uintptr_t tag, void *obj) {
  return fpprt_object_size_(tag, obj);
}

/* ---- static roots ------------------------------------------------------ */

void fpprt_add_static_roots(fpprt_ref *base, size_t n) {
  size_t i = heap_roots_.nranges++;
  heap_roots_.ranges = realloc(heap_roots_.ranges,
                               heap_roots_.nranges
                               * sizeof(*heap_roots_.ranges));
  if (!heap_roots_.ranges) abort();
  heap_roots_.ranges[i] = (struct fpprt_static_range){ base, n };
}

/* ---- identity hash ----------------------------------------------------- */

/* idhash is SHARED state across mutators: one lock around bucket access.
 * The insert path allocates (which may collect and rehash), so the lock is
 * released before allocation and the bucket re-searched after. */
static pthread_mutex_t idh_lock_ = PTHREAD_MUTEX_INITIALIZER;

static uintptr_t idh_find_(fpprt_ref o) {
  size_t b = idh_bucket_of_((uintptr_t)o, idh_nbuckets_);
  for (struct gc_ephemeron *e = idh_buckets_[b]
         ? gc_ephemeron_chain_head(&idh_buckets_[b]) : NULL;
       e; e = gc_ephemeron_chain_next(e)) {
    if (gc_ref_value(gc_ephemeron_key(e)) == (uintptr_t)o) {
      fpprt_ref box = (fpprt_ref)gc_ref_value(gc_ephemeron_value(e));
      return *(uintptr_t *)fpprt_elems(box);
    }
  }
  return 0;
}

uintptr_t fpprt_idhash(fpprt_ref o) {
  pthread_mutex_lock(&idh_lock_);
  uintptr_t found = idh_find_(o);
  pthread_mutex_unlock(&idh_lock_);
  if (found) return found;
  /* first ask: assign. The allocations below can collect, which MOVES o
   * and rehashes the table — hold o in a frame, and NEVER hold the lock
   * across an allocation (the holder would block a collection another
   * thread started). Re-search under the lock before inserting: a racing
   * thread may have assigned meanwhile, and ITS hash must win. */
  FPPRT_FRAME(f, 2);
  f_slots[0] = o;
  fpprt_ref box = fpprt_alloc_array(FPPRT_TID_HASHBOX, 1);
  f_slots[1] = box;
  struct gc_ephemeron *e = gc_allocate_ephemeron(mut_);
  ((struct fpprt_header *)e)->tag = ((uintptr_t)FPPRT_TID_EPHEMERON << 1) | 1;
  gc_ephemeron_init(mut_, e, gc_ref((uintptr_t)f_slots[0]),
                    gc_ref((uintptr_t)f_slots[1]));
  pthread_mutex_lock(&idh_lock_);
  uintptr_t h = idh_find_(f_slots[0]);
  if (!h) {
    idh_next_ = idh_next_ * 0xd1342543de82ef95ull + 0x2545f4914f6cdd1dull;
    h = idh_next_ >> 3;
    if (!h) h = 1;
    *(uintptr_t *)fpprt_elems(f_slots[1]) = h;
    size_t b = idh_bucket_of_((uintptr_t)f_slots[0], idh_nbuckets_);
    gc_ephemeron_chain_push(&idh_buckets_[b], e);
    idh_count_++;
    if (idh_count_ > idh_nbuckets_ * 4)
      idh_rebuild_(idh_buckets_, idh_nbuckets_, idh_nbuckets_ * 2);
  }
  pthread_mutex_unlock(&idh_lock_);
  FPPRT_LEAVE(f);
  return h;
}

/* ---- pinning ----------------------------------------------------------- */

int fpprt_can_pin(void) {
  return gc_can_pin_objects();
}

void fpprt_pin(fpprt_ref o) {
  if (!gc_can_pin_objects()) {
    fprintf(stderr, "fpprt: this collector cannot pin (build with mmc)\n");
    abort();
  }
  gc_pin_object(mut_, gc_ref((uintptr_t)o));
}

void fpprt_unpin(fpprt_ref o) {
  // temporary pinning: allow the object to move again at the next collection.
  if (!gc_can_pin_objects()) return;
  gc_unpin_object(mut_, gc_ref((uintptr_t)o));
}

/* ---- control ----------------------------------------------------------- */

void fpprt_collect(void) { gc_collect(mut_, GC_COLLECTION_COMPACTING); }
void fpprt_safepoint(void) { gc_safepoint(mut_); }

/* ---- threads: one GC mutator per OS thread ----------------------------- */

void fpprt_thread_attach(void) {
  if (mut_) return;
  mut_ = gc_init_for_thread(gc_empty_stack_addr(), heap_);
  roots_.top = (struct fpprt_frame_intern **)&fpprt_top_frame;
  gc_mutator_set_roots(mut_, &roots_);
  if (gc_cooperative_safepoint_kind() != GC_COOPERATIVE_SAFEPOINT_NONE)
    fpprt_sp_flag_ = gc_safepoint_flag_loc(mut_);
}

void fpprt_thread_detach(void) {
  if (!mut_) return;
  gc_finish_for_thread(mut_);
  mut_ = NULL;
}

/* park while BLOCKED outside GC'd code (a barrier or lock wait): the
 * collector may run without this thread reaching a safepoint */
void fpprt_thread_park(void) { gc_deactivate(mut_); }
void fpprt_thread_unpark(void) { gc_reactivate(mut_); }
size_t fpprt_allocated_bytes(void) { return gc_allocation_counter(heap_); }

/* ---- the worker pool ---------------------------------------------------
 * Fixed, sized to the hardware, created at first dispatch. The unit of
 * work is a CHUNK [lo,hi) of a dense index range; workers grab chunks off
 * one atomic cursor (deques arrive with the phase engine — one cursor is
 * enough while every dispatch is a single phase). The caller participates
 * and PARKS while waiting, so collection never stalls on a joining
 * thread; workers park between dispatches for the same reason. */

#include <unistd.h>
#include <sched.h>

#define FPP_POOL_MAX 16

typedef struct {
  fpp_pool_kernel kernel;
  void *env;
  int n;
  int chunk;
} fpp_dispatch;

static pthread_t pool_threads_[FPP_POOL_MAX];
static int pool_size_ = 0;               /* workers, excluding the caller */
static int pool_started_ = 0;
static pthread_mutex_t pool_mu_ = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t pool_go_ = PTHREAD_COND_INITIALIZER;
static pthread_cond_t pool_done_ = PTHREAD_COND_INITIALIZER;
static fpp_dispatch pool_job_;
static unsigned long pool_gen_ = 0;      /* bumps per dispatch            */
static int pool_cursor_ = 0;             /* next chunk start              */
static int pool_active_ = 0;             /* threads still in the dispatch */

static void pool_work_(void) {
  for (;;) {
    int lo;
    pthread_mutex_lock(&pool_mu_);
    lo = pool_cursor_;
    pool_cursor_ += pool_job_.chunk;
    pthread_mutex_unlock(&pool_mu_);
    if (lo >= pool_job_.n) return;
    int hi = lo + pool_job_.chunk;
    if (hi > pool_job_.n) hi = pool_job_.n;
    pool_job_.kernel(pool_job_.env, lo, hi);
    fpprt_safepoint();
  }
}

static void *pool_main_(void *arg) {
  (void)arg;
  fpprt_thread_attach();
  unsigned long seen = 0;
  for (;;) {
    fpprt_thread_park();
    pthread_mutex_lock(&pool_mu_);
    while (pool_gen_ == seen) pthread_cond_wait(&pool_go_, &pool_mu_);
    seen = pool_gen_;
    pthread_mutex_unlock(&pool_mu_);
    fpprt_thread_unpark();
    pool_work_();
    pthread_mutex_lock(&pool_mu_);
    pool_active_--;
    if (pool_active_ == 0) pthread_cond_signal(&pool_done_);
    pthread_mutex_unlock(&pool_mu_);
  }
  return NULL;
}

/* a collector with no cooperative safepoint cannot stop a second mutator
 * (semi refuses one outright), so a pool dispatch must run inline there */
int fpprt_threads_ok(void) {
  return gc_cooperative_safepoint_kind() != GC_COOPERATIVE_SAFEPOINT_NONE;
}

int fpp_pool_size(void) {
  long c = sysconf(_SC_NPROCESSORS_ONLN);
  int p = (int)c - 1;
  if (p < 1) p = 1;
  if (p > FPP_POOL_MAX) p = FPP_POOL_MAX;
  return p;
}

void fpp_pool_dispatch(int n, int chunk, fpp_pool_kernel kernel, void *env) {
  if (n <= 0) return;
  if (chunk <= 0) chunk = 1;
  if (!pool_started_) {
    pool_started_ = 1;
    pool_size_ = fpp_pool_size();
    for (int i = 0; i < pool_size_; i++)
      pthread_create(&pool_threads_[i], NULL, pool_main_, NULL);
  }
  pthread_mutex_lock(&pool_mu_);
  pool_job_.kernel = kernel;
  pool_job_.env = env;
  pool_job_.n = n;
  pool_job_.chunk = chunk;
  pool_cursor_ = 0;
  pool_active_ = pool_size_ + 1;
  pool_gen_++;
  pthread_cond_broadcast(&pool_go_);
  pthread_mutex_unlock(&pool_mu_);
  pool_work_();
  pthread_mutex_lock(&pool_mu_);
  pool_active_--;
  if (pool_active_ == 0) pthread_cond_signal(&pool_done_);
  fpprt_thread_park();
  while (pool_active_ != 0) pthread_cond_wait(&pool_done_, &pool_mu_);
  pthread_mutex_unlock(&pool_mu_);
  fpprt_thread_unpark();
}

/* ---- phased dispatch: groups × phases, barrier-as-retirement -----------
 * The index range splits into GROUPS (dense, equal slices); each group
 * runs PHASES in order, and a group's phase p+1 becomes runnable the
 * moment the last chunk of ITS phase p retires — group barriers never
 * join the world, so independent groups pipeline like GPU workgroups.
 * Workers never block at a barrier: they scan for any runnable chunk
 * (starting at a home group for locality — crude stealing) and park only
 * when nothing anywhere is runnable. */

typedef struct {
  int lo, hi;          /* the group's slice of [0, n)      */
  int phase;           /* current phase                    */
  int cursor;          /* next chunk start within the slice */
  int live;            /* chunks not yet retired this phase */
} fpp_group;

#define FPP_GROUP_MAX 256

static fpp_group phased_groups_[FPP_GROUP_MAX];
static int phased_ngroups_ = 0;
static int phased_phases_ = 0;
static int phased_chunk_ = 0;
static int phased_done_ = 0;         /* groups fully finished */
static fpp_phase_kernel phased_kernel_;
static void *phased_env_;

static int phased_chunks_of_(fpp_group *g) {
  int len = g->hi - g->lo;
  return (len + phased_chunk_ - 1) / phased_chunk_;
}

/* grab one runnable chunk; returns phase/lo/hi through the pointers.
 * 0 = nothing runnable ANYWHERE right now, -1 = the whole dispatch is
 * finished. Caller holds pool_mu_. */
static int phased_grab_(int home, int *phase, int *lo, int *hi) {
  if (phased_done_ == phased_ngroups_) return -1;
  for (int k = 0; k < phased_ngroups_; k++) {
    fpp_group *g = &phased_groups_[(home + k) % phased_ngroups_];
    if (g->phase >= phased_phases_) continue;
    if (g->cursor < g->hi) {
      *phase = g->phase;
      *lo = g->cursor;
      *hi = g->cursor + phased_chunk_;
      if (*hi > g->hi) *hi = g->hi;
      g->cursor = *hi;
      return 1;
    }
  }
  return 0;
}

static void phased_retire_(int home) {
  fpp_group *g = &phased_groups_[home];
  g->live--;
  if (g->live == 0) {
    g->phase++;
    if (g->phase >= phased_phases_) phased_done_++;
    else {
      g->cursor = g->lo;
      g->live = phased_chunks_of_(g);
    }
  }
}

static void phased_work_(int home) {
  for (;;) {
    int phase, lo, hi, r;
    pthread_mutex_lock(&pool_mu_);
    r = phased_grab_(home, &phase, &lo, &hi);
    pthread_mutex_unlock(&pool_mu_);
    if (r == -1) return;
    if (r == 0) {
      /* nothing runnable: another group's phase must retire first.
       * Yield rather than spin hot; the retirement that unblocks us is
       * chunks away, not milliseconds. */
      fpprt_safepoint();
      sched_yield();
      continue;
    }
    phased_kernel_(phased_env_, phase, lo, hi);
    fpprt_safepoint();
    pthread_mutex_lock(&pool_mu_);
    /* which group did [lo,hi) belong to — recompute from lo */
    for (int gi = 0; gi < phased_ngroups_; gi++)
      if (lo >= phased_groups_[gi].lo && lo < phased_groups_[gi].hi) {
        phased_retire_(gi);
        break;
      }
    pthread_mutex_unlock(&pool_mu_);
  }
}

/* the pool's generic job hook: a phased dispatch rides the same workers */
static void phased_pool_kernel_(void *env, int lo, int hi) {
  (void)env; (void)hi;
  phased_work_(lo);   /* lo doubles as the worker's home group */
}

void fpp_pool_dispatch_phased(int n, int chunk, int groups, int phases,
                              fpp_phase_kernel kernel, void *env) {
  if (n <= 0 || phases <= 0) return;
  if (groups <= 0) groups = 1;
  if (groups > FPP_GROUP_MAX) groups = FPP_GROUP_MAX;
  if (groups > n) groups = n;
  if (chunk <= 0) {
    chunk = n / (groups * 8) + 1;
    if (chunk < 1) chunk = 1;
  }
  phased_kernel_ = kernel;
  phased_env_ = env;
  phased_chunk_ = chunk;
  phased_ngroups_ = groups;
  phased_phases_ = phases;
  phased_done_ = 0;
  int base = n / groups, rem = n % groups, at = 0;
  for (int g = 0; g < groups; g++) {
    int len = base + (g < rem ? 1 : 0);
    phased_groups_[g].lo = at;
    phased_groups_[g].hi = at + len;
    phased_groups_[g].phase = 0;
    phased_groups_[g].cursor = at;
    phased_groups_[g].live = phased_chunks_of_(&phased_groups_[g]);
    at += len;
  }
  /* every pool thread (plus the caller) becomes a phased worker with a
   * distinct home group; the plain dispatch machinery provides the fan
   * out and the join */
  int workers = pool_started_ ? pool_size_ + 1 : fpp_pool_size() + 1;
  fpp_pool_dispatch(workers, 1, phased_pool_kernel_, NULL);
}

/* ---- the uniqueness query ----------------------------------------------
 * "Does anything on the HEAP (or in a static) point at x?" — counted up
 * to 2, by an on-demand mark from the roots. Stack/frame edges are
 * DELIBERATELY excluded: they are the asking caller's own transient view,
 * and codegen decides how many frame slots a value transits. Ephemerons
 * are excluded too (the idhash table must not pin uniqueness).
 * Single-mutator use: run it outside parallel sections. */

struct uniq_set { uintptr_t *tab; size_t cap, n; };

static int uniq_add_(struct uniq_set *s, uintptr_t v) {
  if (s->n * 4 >= s->cap * 3) {
    size_t ncap = s->cap ? s->cap * 2 : 1024;
    uintptr_t *nt = calloc(ncap, sizeof(uintptr_t));
    for (size_t i = 0; i < s->cap; i++)
      if (s->tab[i]) {
        size_t j = (s->tab[i] >> 4) & (ncap - 1);
        while (nt[j]) j = (j + 1) & (ncap - 1);
        nt[j] = s->tab[i];
      }
    free(s->tab);
    s->tab = nt;
    s->cap = ncap;
  }
  size_t j = (v >> 4) & (s->cap - 1);
  while (s->tab[j]) {
    if (s->tab[j] == v) return 0;
    j = (j + 1) & (s->cap - 1);
  }
  s->tab[j] = v;
  s->n++;
  return 1;
}

int fpprt_heap_refs_upto2(fpprt_ref target) {
  if (!target) return 0;
  struct uniq_set seen = { NULL, 0, 0 };
  size_t wcap = 4096, wn = 0;
  uintptr_t *work = malloc(wcap * sizeof(uintptr_t));
  int count = 0;
  /* seed: statics (ranges); ephemeron buckets skipped by design */
  for (size_t r = 0; r < heap_roots_.nranges; r++)
    for (size_t i = 0; i < heap_roots_.ranges[r].n; i++) {
      uintptr_t v = (uintptr_t)heap_roots_.ranges[r].base[i];
      if (!v || (v & 1)) continue;
      if (v == (uintptr_t)target) { count++; }
      else if (uniq_add_(&seen, v)) {
        if (wn == wcap) { wcap *= 2; work = realloc(work, wcap * sizeof(uintptr_t)); }
        work[wn++] = v;
      }
    }
  /* stack frames seed TRAVERSAL (their referents are live and may hold
   * heap edges to the target) but a frame slot equal to the target does
   * NOT count */
  for (struct fpprt_frame *fr = fpprt_top_frame; fr && count < 2; fr = fr->prev)
    for (size_t i = 0; i < fr->nslots; i++) {
      uintptr_t v = (uintptr_t)fr->slots[i];
      if (!v || (v & 1) || v == (uintptr_t)target) continue;
      if (uniq_add_(&seen, v)) {
        if (wn == wcap) { wcap *= 2; work = realloc(work, wcap * sizeof(uintptr_t)); }
        work[wn++] = v;
      }
    }
  while (wn > 0 && count < 2) {
    uintptr_t o = work[--wn];
    uintptr_t tag = *(uintptr_t *)o;
    struct fpprt_type_intern *t = &fpprt_types_[tag >> 1];
    uintptr_t *fields = NULL;
    size_t nfields = 0;
    if (t->kind == FPPRT_EMB_KIND_STRUCT) {
      for (uint32_t k = 0; k < t->nrefs; k++) {
        uintptr_t v = *(uintptr_t *)((char *)o + t->refoffs[k]);
        if (!v || (v & 1)) continue;
        if (v == (uintptr_t)target) { if (++count >= 2) break; }
        else if (uniq_add_(&seen, v)) {
          if (wn == wcap) { wcap *= 2; work = realloc(work, wcap * sizeof(uintptr_t)); }
          work[wn++] = v;
        }
      }
    } else if (t->kind == FPPRT_EMB_KIND_REF_ARRAY) {
      nfields = ((uintptr_t *)o)[1];
      fields = (uintptr_t *)o + 2;
      for (size_t k = 0; k < nfields; k++) {
        uintptr_t v = fields[k];
        if (!v || (v & 1)) continue;
        if (v == (uintptr_t)target) { if (++count >= 2) break; }
        else if (uniq_add_(&seen, v)) {
          if (wn == wcap) { wcap *= 2; work = realloc(work, wcap * sizeof(uintptr_t)); }
          work[wn++] = v;
        }
      }
    }
    /* scalar/pod arrays carry no refs; ephemerons skipped */
  }
  free(work);
  free(seen.tab);
  return count >= 2 ? 2 : count;
}
