/* The Whippet embedder API, implemented over fpprt's object model.
 * Included by the collector's translation units (see Makefile): everything
 * here must be `static inline` and cheap — gc_trace_object is the inner
 * loop of every collection.
 *
 * Tag word protocol (shared with fpprt.h):
 *   live:      (typeid << 1) | 1
 *   busy:      0                      (mid-forwarding, parallel copy)
 *   forwarded: new address            (aligned, bit 0 = 0)
 */
#ifndef FPPRT_EMBEDDER_H
#define FPPRT_EMBEDDER_H

#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <stddef.h>
#include <stdint.h>

#include "gc-atomics.h"
#include "gc-config.h"
#include "gc-embedder-api.h"
#include "gc-ephemeron.h"

struct fpprt_type_intern {
  uint32_t size;
  uint32_t kind;
  uint32_t nrefs;
  const uint32_t *refoffs;
  const char *name;
};
/* the type table lives in fpprt.c */
extern struct fpprt_type_intern *fpprt_types_;
extern uint32_t fpprt_ntypes_;

/* DEBUG: see the range-root probe in gc_trace_heap_roots. Read once — a
 * collection walks two million slots and getenv per slot is not viable. */
uint32_t fpprt_dbg_mask_(void) __attribute__((weak));
#define FPPRT_DBG_ROOTCHECK 1u
#define FPPRT_DBG_UNTRACED  2u
#define FPPRT_DBG_HEAPAUDIT 4u
#define FPPRT_DBG_GCLOG     8u
#define FPPRT_DBG_POISON    16u
static inline int fpprt_rootcheck_(void) {
#ifdef __wasm__
  static int v = -1;
  if (v < 0) {
    const char *s = getenv("FPPRT_ROOTCHECK");
    v = (s && *s == '1') ? 1 : ((s && *s == '2') ? 2 : 0);
  }
  if (!v && fpprt_dbg_mask_ && (fpprt_dbg_mask_() & FPPRT_DBG_ROOTCHECK)) return 1;
  return v;
#else
  /* wasm only: a RANGE root is the wasm backend's shadow stack, and the probe
   * bounds its read against linear memory, which has no native counterpart */
  return 0;
#endif
}

/* FPPRT_UNTRACED=1: audit the slots the collector is told to SKIP — an
 * FK_STRUCT word that is not on the refoffs map, an FK_TAGGED word in the raw
 * metadata prefix. A live pointer there is invisible to the collector, so it is
 * never updated and nothing else can notice.
 *
 * Its OWN flag, not a third FPPRT_ROOTCHECK mode: folded in there it also
 * switched on the aborting edge checks, which changed the failure before the
 * audit could say anything. */
static inline int fpprt_untraced_(void) {
#ifdef __wasm__
  static int v = -1;
  if (v < 0) { const char *s = getenv("FPPRT_UNTRACED"); v = (s && *s == '1'); }
  if (!v && fpprt_dbg_mask_ && (fpprt_dbg_mask_() & FPPRT_DBG_UNTRACED)) return 1;
  return v;
#else
  return 0;
#endif
}

#define FPPRT_EMB_KIND_STRUCT 0u
#define FPPRT_EMB_KIND_REF_ARRAY 1u
#define FPPRT_EMB_KIND_SCALAR_ARRAY 2u
#define FPPRT_EMB_KIND_EPHEMERON 3u
#define FPPRT_EMB_KIND_POD_ARRAY 4u
#define FPPRT_EMB_KIND_TAGGED 5u
#define FPPRT_EMB_KIND_TAGGED_MAP 6u

struct fpprt_header { uintptr_t tag; };

/* census of what the TAGGED walk meets (see gc_trace_object) */
extern uint64_t fpprt_tagged_seen_;
extern uint64_t fpprt_badfield_;
extern uint64_t fpprt_tagged_ptr_;

#define GC_EMBEDDER_EPHEMERON_HEADER struct fpprt_header header;
#define GC_EMBEDDER_FINALIZER_HEADER struct fpprt_header header;

static inline uintptr_t *fpprt_tag_word_(struct gc_ref ref) {
  return &((struct fpprt_header *)gc_ref_heap_object(ref))->tag;
}

static inline size_t fpprt_align_(size_t n) {
  return (n + sizeof(uintptr_t) - 1) & ~(sizeof(uintptr_t) - 1);
}

static inline size_t fpprt_object_size_(uintptr_t tag, void *obj) {
  struct fpprt_type_intern *t = &fpprt_types_[tag >> 1];
  switch (t->kind) {
  case FPPRT_EMB_KIND_STRUCT:
    return t->size;
  case FPPRT_EMB_KIND_REF_ARRAY:
    return 2 * sizeof(uintptr_t)
      + ((uintptr_t *)obj)[1] * sizeof(uintptr_t);
  case FPPRT_EMB_KIND_SCALAR_ARRAY:
  case FPPRT_EMB_KIND_POD_ARRAY:
    return fpprt_align_(2 * sizeof(uintptr_t)
                        + ((uintptr_t *)obj)[1] * (size_t)t->size);
  case FPPRT_EMB_KIND_TAGGED:
    return t->size;
  case FPPRT_EMB_KIND_EPHEMERON:
  default:
    return gc_ephemeron_size();
  }
}

static inline int gc_is_valid_conservative_ref_displacement(uintptr_t d) {
  return d == 0;
}
static inline size_t gc_finalizer_priority_count(void) { return 2; }

/* no second (extern) space in v0 — so reaching here means the collector was
 * handed an edge that is in NEITHER the semispace NOR the large-object space:
 * a pointer to nowhere. It used to crash silently, which is why this was the
 * hardest failure in the hunt to place; say what the pointer was. */
static inline int gc_extern_space_visit(struct gc_extern_space *space,
                                        struct gc_ref ref) {
#ifdef __wasm__
  uintptr_t v = gc_ref_value(ref);
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  uintptr_t hv = (v && !(v & 1) && v <= lim - sizeof(uintptr_t))
                   ? *(uintptr_t *)v : 0;
  fprintf(stderr, "EXTERNVISIT ref=0x%08x hdr=0x%08x memsize=0x%08x\n",
          (unsigned)v, (unsigned)hv, (unsigned)lim);
  fflush(stderr);
#endif
  GC_CRASH();
}
static inline void gc_extern_space_start_gc(struct gc_extern_space *space,
                                            int is_minor_gc) {}
static inline void gc_extern_space_finish_gc(struct gc_extern_space *space,
                                             int is_minor_gc) {}

/* FPP_GC_CENSUS builds: bytes traced per typeid, dumped by fpprt.c */
#ifdef FPP_GC_CENSUS
extern size_t fpprt_census_[4096];
#endif


#ifdef __wasm__
/* DEBUG (FPPRT_ROOTCHECK=1): is `v` a plausible edge — an address whose header
 * is an odd (tid<<1)|1 of a registered type?
 *
 * A COPYING COLLECTOR MAKES THIS SUBTLER THAN IT LOOKS. `gc_object_forward_
 * nonatomic` overwrites the header with the object's NEW address, so a
 * perfectly good edge to an already-forwarded object reads an EVEN header. The
 * first version of this check called that a bad field and aborted on it — it
 * fingered `Index`, a one-field class whose one field is a genuine reference,
 * and sent me chasing a compiler bug that was not there. Follow one hop of
 * forwarding before passing judgement. */
static inline int fpprt_plausible_ref_(uintptr_t v) {
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if (!v || (v & 1) || v + sizeof(uintptr_t) > lim) return 0;
  uintptr_t hv = *(uintptr_t *)v;
  if (hv & 1) return (hv >> 1) < fpprt_ntypes_;
  /* even: a forwarding pointer. The object it names must be a real one. */
  if (!hv || hv + sizeof(uintptr_t) > lim) return 0;
  uintptr_t hv2 = *(uintptr_t *)hv;
  return (hv2 & 1) && ((hv2 >> 1) < fpprt_ntypes_);
}
#endif

static inline size_t gc_trace_object(struct gc_ref ref,
                                     void (*visit)(struct gc_edge edge,
                                                   struct gc_heap *heap,
                                                   void *visit_data),
                                     struct gc_heap *heap,
                                     void *trace_data) {
  void *obj = gc_ref_heap_object(ref);
  uintptr_t tag = *fpprt_tag_word_(ref);
#ifdef __wasm__
  /* DEBUG (FPPRT_ROOTCHECK=1): the TAG ITSELF, before it indexes the type
   * table. An object reached through a bogus edge has a header that is not an
   * odd (tid<<1)|1 of a registered type, and indexing on it reads a garbage
   * kind/size — which faults somewhere else entirely, naming nothing. */
  if (fpprt_rootcheck_() && (!(tag & 1) || (tag >> 1) >= fpprt_ntypes_)) {
    fprintf(stderr, "BADOBJ at=0x%08x tag=0x%08x ntypes=%zu\n",
            (unsigned)(uintptr_t)obj, (unsigned)tag, (size_t)fpprt_ntypes_);
    abort();
  }
#endif
  struct fpprt_type_intern *t = &fpprt_types_[tag >> 1];
#ifdef FPP_GC_CENSUS
  if ((tag >> 1) < 4096)
    fpprt_census_[tag >> 1] += fpprt_object_size_(tag, obj);
#endif
  switch (t->kind) {
  case FPPRT_EMB_KIND_STRUCT:
#ifdef __wasm__
    /* DEBUG (FPPRT_UNTRACED=1): the OTHER half of the claim. The refoffs map
     * says which slots hold pointers; nothing ever checked the slots it leaves
     * OUT. A live pointer in one of those is invisible to the collector — never
     * traced, never updated, stale the moment anything moves, and no BADFIELD
     * can see it because the collector does not look there.
     *
     * A raw scalar pointing exactly at a valid object header is possible but
     * rare; the real thing shows up as many hits from ONE holder tid. */
    if (visit && fpprt_untraced_()) {
      uint32_t nw = t->size / (uint32_t)sizeof(uintptr_t);
      uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
      for (uint32_t w = 1; w < nw; w++) {
        uint32_t off = w * (uint32_t)sizeof(uintptr_t);
        int traced = 0;
        for (uint32_t i = 0; i < t->nrefs; i++)
          if (t->refoffs[i] == off) { traced = 1; break; }
        if (traced) continue;
        /* the bound is written as a SUBTRACTION: `v + 4 > lim` wraps for a
         * raw scalar near 2^32 and lets the read through, which is an
         * out-of-bounds fault inside the collector — the audit crashing on the
         * very noise it exists to ignore. */
        uintptr_t v = *(uintptr_t *)((char *)obj + off);
        if (!v || (v & 1) || v < (1u << 20) || v > lim - sizeof(uintptr_t))
          continue;
        uintptr_t hv = *(uintptr_t *)v;
        /* THE INTERESTING CASE IS THE FORWARDED ONE. This used to require the
         * target to be a LIVE object and skip everything else — which skips
         * precisely the slot that matters: one holding a pointer to something
         * that has already MOVED and will never be updated, whose header is an
         * even forwarding address. The audit reported zero for two rounds
         * because of that, and the zero was recorded as a theory ruled out. */
        if (!(hv & 1) || (hv >> 1) >= fpprt_ntypes_) {
          if (!hv || (hv & 1) || hv > lim - sizeof(uintptr_t)) continue;
          uintptr_t h2 = *(uintptr_t *)hv;
          if (!(h2 & 1) || (h2 >> 1) >= fpprt_ntypes_) continue;
          fprintf(stderr,
                  "UNTRACED-STALE tid=%zu <%s> off=%u val=0x%08x FORWARDED to 0x%08x\n",
                  (size_t)(tag >> 1), t->name ? t->name : "?", (unsigned)off,
                  (unsigned)v, (unsigned)hv);
          fpprt_badfield_++;
          continue;
        }
        fprintf(stderr, "UNTRACED tid=%zu <%s> off=%u of=%u val=0x%08x -> tid=%zu\n",
                (size_t)(tag >> 1), t->name ? t->name : "?", (unsigned)off,
                (unsigned)nw, (unsigned)v, (size_t)(hv >> 1));
        fpprt_badfield_++;
      }
    }
#endif
    if (visit)
      for (uint32_t i = 0; i < t->nrefs; i++) {
        uintptr_t *slot = (uintptr_t *)((char *)obj + t->refoffs[i]);
        /* a slot on the map can hold a TAGGED SCALAR (bit 0 set) where its
         * static type is generic — those are values, not edges */
#ifdef __wasm__
        /* DEBUG (FPPRT_ROOTCHECK=1): see the tagged case below — a RAW scalar
         * on the refoffs map is about to be followed as an edge. */
        if (fpprt_rootcheck_() && *slot && !(*slot & 1)) {
          uintptr_t v = *slot;
          uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
          uintptr_t hv = (v + sizeof(uintptr_t) <= lim) ? *(uintptr_t *)v : 0;
          if (!fpprt_plausible_ref_(v)) {
            /* word 1 of the payload names a CLOSURE's code-table index —
             * which is the only handle back to the lambda that built it, so
             * print it: a bad capture slot is otherwise an anonymous shape. */
            uintptr_t w0 = *(uintptr_t *)((char *)obj + sizeof(uintptr_t));
            uintptr_t w1 = *(uintptr_t *)((char *)obj + 2 * sizeof(uintptr_t));
            fprintf(stderr,
                    "BADFIELD tid=%zu <%s> kind=struct refslot=%u off=%u at=0x%08x "
                    "val=0x%08x hdr=0x%08x w0=0x%08x w1=%u\n",
                    (size_t)(tag >> 1), t->name ? t->name : "?",
                    (unsigned)i, (unsigned)t->refoffs[i],
                    (unsigned)(uintptr_t)slot, (unsigned)v, (unsigned)hv,
                    (unsigned)w0, (unsigned)w1);
            /* FPPRT_ROOTCHECK=2: report and keep going, as the tagged case
             * below does — one bad slot reads as corruption, many from one
             * creator read as a systematic compiler bug. */
            if (fpprt_rootcheck_() == 2) { fpprt_badfield_++; continue; }
            abort();
          }
        }
#endif
        if (*slot && !(*slot & 1))
          visit(gc_edge(slot), heap, trace_data);
      }
    return t->size;
  case FPPRT_EMB_KIND_TAGGED:
    /* the wasm-linear backend's uniform value model: every body word is
     * either a tagged scalar (bit 0 set) or a heap pointer (even). No
     * refoffs map — scan all words from `nrefs` (the first-payload index,
     * skipping the header and any raw metadata) and follow the even ones. */
    if (visit) {
      uintptr_t *w = (uintptr_t *)obj;
      uint32_t n = t->size / (uint32_t)sizeof(uintptr_t);
#ifdef __wasm__
      /* DEBUG (FPPRT_UNTRACED=1): the RAW METADATA PREFIX, words 1..nrefs-1,
       * which this tracer skips by construction. Same claim as the FK_STRUCT
       * audit and the same reason to test it: a pointer parked in a slot the
       * collector is told to skip is never updated, and nothing else can see
       * it. A union's tag lives here, so a hit is a shape that put a payload
       * where the metadata goes. */
      if (fpprt_untraced_()) {
        uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
        for (uint32_t i = 1; i < t->nrefs && i < n; i++) {
          uintptr_t v = w[i];
          if (!v || (v & 1) || v < (1u << 20) || v > lim - sizeof(uintptr_t))
            continue;
          uintptr_t hv = *(uintptr_t *)v;
          if (!(hv & 1) || (hv >> 1) >= fpprt_ntypes_) {
            /* see the FK_STRUCT case: a FORWARDED target is the finding */
            if (!hv || (hv & 1) || hv > lim - sizeof(uintptr_t)) continue;
            uintptr_t h2 = *(uintptr_t *)hv;
            if (!(h2 & 1) || (h2 >> 1) >= fpprt_ntypes_) continue;
            fprintf(stderr,
                    "UNTRACED-STALE tid=%zu <%s> kind=tagged prefix=%u "
                    "val=0x%08x FORWARDED to 0x%08x\n",
                    (size_t)(tag >> 1), t->name ? t->name : "?", (unsigned)i,
                    (unsigned)v, (unsigned)hv);
            fpprt_badfield_++;
            continue;
          }
          fprintf(stderr,
                  "UNTRACED tid=%zu <%s> kind=tagged prefix=%u of=%u "
                  "val=0x%08x -> tid=%zu\n",
                  (size_t)(tag >> 1), t->name ? t->name : "?", (unsigned)i,
                  (unsigned)t->nrefs, (unsigned)v, (size_t)(hv >> 1));
          fpprt_badfield_++;
        }
      }
      /* DEBUG (FPPRT_ROOTCHECK=1): the range check above covers the shadow
       * stack; this is the same check for an OBJECT's payload. An even word
       * here is about to be followed as an edge, so its header must be an odd
       * (tid<<1)|1 of a registered type. A RAW scalar stored in a tagged slot
       * faults deep in the collector with nothing named; this prints the
       * holder's TID first — and with FPP_CELLDBG=1 that tid names the
       * function that built the cell. */
      if (fpprt_rootcheck_())
        for (uint32_t i = t->nrefs; i < n; i++) {
          uintptr_t v = w[i];
          if (!v || (v & 1)) continue;
          if (fpprt_plausible_ref_(v)) continue;
          uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
          uintptr_t hv = (v + sizeof(uintptr_t) <= lim) ? *(uintptr_t *)v : 0;
          fprintf(stderr,
                  "BADFIELD tid=%zu <%s> kind=tagged slot=%u of=%u at=0x%08x "
                  "val=0x%08x hdr=0x%08x\n",
                  (size_t)(tag >> 1), t->name ? t->name : "?",
                  (unsigned)i, (unsigned)n,
                  (unsigned)(uintptr_t)&w[i], (unsigned)v, (unsigned)hv);
          /* FPPRT_ROOTCHECK=2: report and keep going (skipping the bad edge)
           * rather than abort on the first. ONE bad cell among millions reads
           * as memory corruption; many, all from one creator, reads as a
           * systematic compiler bug — and those want opposite investigations. */
          if (fpprt_rootcheck_() == 2) { fpprt_badfield_++; continue; }
          abort();
        }
#endif
      for (uint32_t i = t->nrefs; i < n; i++) {
        /* DOES A TAGGED SCALAR EVER ACTUALLY TURN UP? The scanned form exists
         * to carry one: a slot that may hold an odd tagged word instead of a
         * pointer. Count what the walk actually meets, so the question "can we
         * drop tagged scalars" is answered by measurement. */
        if (w[i] & 1) fpprt_tagged_seen_++;
        else if (w[i]) { fpprt_tagged_ptr_++; visit(gc_edge(&w[i]), heap, trace_data); }
      }
    }
    return t->size;
  case FPPRT_EMB_KIND_TAGGED_MAP:
    /* the tagged walk, restricted to the slots the compiler could NOT rule
     * out. A statically-raw slot is simply not in the map, which is what
     * makes this conservative where plain TAGGED is not — see fpprt.h. */
    if (visit) {
      uintptr_t *w = (uintptr_t *)obj;
      for (uint32_t k = 0; k < t->nrefs; k++) {
        uintptr_t *slot = (uintptr_t *)((char *)w + t->refoffs[k]);
        if (*slot & 1) fpprt_tagged_seen_++;
        else if (*slot) { fpprt_tagged_ptr_++; visit(gc_edge(slot), heap, trace_data); }
      }
    }
    return t->size;
  case FPPRT_EMB_KIND_REF_ARRAY: {
    uintptr_t len = ((uintptr_t *)obj)[1];
    if (visit) {
      uintptr_t *elems = (uintptr_t *)obj + 2;
      for (uintptr_t i = 0; i < len; i++)
        if (elems[i] && !(elems[i] & 1))
          visit(gc_edge(&elems[i]), heap, trace_data);
    }
    return 2 * sizeof(uintptr_t) + len * sizeof(uintptr_t);
  }
  case FPPRT_EMB_KIND_SCALAR_ARRAY:
    return fpprt_align_(2 * sizeof(uintptr_t)
                        + ((uintptr_t *)obj)[1] * (size_t)t->size);
  case FPPRT_EMB_KIND_POD_ARRAY: {
    uintptr_t len = ((uintptr_t *)obj)[1];
    if (visit) {
      char *elems = (char *)obj + 2 * sizeof(uintptr_t);
      for (uintptr_t i = 0; i < len; i++) {
        char *e = elems + i * (size_t)t->size;
        for (uint32_t r = 0; r < t->nrefs; r++) {
          uintptr_t *slot = (uintptr_t *)(e + t->refoffs[r]);
          if (*slot && !(*slot & 1))
            visit(gc_edge(slot), heap, trace_data);
        }
      }
    }
    return fpprt_align_(2 * sizeof(uintptr_t) + len * (size_t)t->size);
  }
  case FPPRT_EMB_KIND_EPHEMERON:
    if (visit)
      gc_trace_ephemeron((struct gc_ephemeron *)obj, visit, heap, trace_data);
    return gc_ephemeron_size();
  default:
    /* an object whose KIND is not one of the six: the tag was valid (BADOBJ
     * checks that) but the table row is not, which is a registration bug */
    fprintf(stderr, "EMBCRASH unknown kind=%u tid=%zu\n",
            (unsigned)t->kind, (size_t)(tag >> 1));
    GC_CRASH();
  }
}

/* ---- roots: the shadow stack ------------------------------------------- */

struct fpprt_frame_pod_intern {
  char *base;
  uint32_t tid;
};
struct fpprt_frame_intern {
  struct fpprt_frame_intern *prev;
  uint32_t nslots;
  uintptr_t *slots;
  uint32_t npods;
  struct fpprt_frame_pod_intern *pods;
};
struct gc_mutator_roots {
  struct fpprt_frame_intern **top; /* &fpprt_top_frame */
};
struct fpprt_static_range {
  uintptr_t *base;
  size_t n;
};

struct gc_heap_roots {
  uintptr_t *statics;              /* the idhash buckets */
  size_t nstatics;
  struct fpprt_static_range *ranges; /* compiler-registered global roots */
  size_t nranges;
};

static inline void gc_trace_mutator_roots(struct gc_mutator_roots *roots,
                                          void (*trace_edge)(struct gc_edge edge,
                                                             struct gc_heap *heap,
                                                             void *trace_data),
                                          struct gc_heap *heap,
                                          void *trace_data) {
  if (!roots) return;
  for (struct fpprt_frame_intern *f = *roots->top; f; f = f->prev) {
    for (uint32_t i = 0; i < f->nslots; i++)
      if (f->slots[i] && !(f->slots[i] & 1))
        trace_edge(gc_edge(&f->slots[i]), heap, trace_data);
    /* stack structs: the type table's blob offsets apply to base */
    for (uint32_t i = 0; i < f->npods; i++) {
      if (!f->pods[i].base) continue;
      struct fpprt_type_intern *t = &fpprt_types_[f->pods[i].tid];
      for (uint32_t r = 0; r < t->nrefs; r++) {
        uintptr_t *slot =
            (uintptr_t *)(f->pods[i].base + t->refoffs[r]);
        if (*slot && !(*slot & 1))
          trace_edge(gc_edge(slot), heap, trace_data);
      }
    }
  }
}

static inline void gc_trace_heap_roots(struct gc_heap_roots *roots,
                                       void (*trace_edge)(struct gc_edge edge,
                                                          struct gc_heap *heap,
                                                          void *trace_data),
                                       struct gc_heap *heap,
                                       void *trace_data) {
  if (!roots) return;
  for (size_t i = 0; i < roots->nstatics; i++) {
#ifdef __wasm__
    /* DEBUG (FPPRT_ROOTCHECK=1): the STATIC roots — the globals' slots — were
     * never validated, only the ranges below. A global holding a raw scalar
     * lands here and is followed as an edge. */
    if (fpprt_rootcheck_() && roots->statics[i] && !(roots->statics[i] & 1)) {
      uintptr_t v = roots->statics[i];
      uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
      uintptr_t hv = 0;
      int ok = 0;
      if (v + sizeof(uintptr_t) <= lim) {
        hv = *(uintptr_t *)v;
        ok = (hv & 1) && ((hv >> 1) < fpprt_ntypes_);
      }
      if (!ok) {
        fprintf(stderr,
                "BADSTATIC slot=%zu of=%zu at=0x%08x val=0x%08x hdr=0x%08x\n",
                i, roots->nstatics, (unsigned)(uintptr_t)&roots->statics[i],
                (unsigned)v, (unsigned)hv);
        abort();
      }
    }
#endif
    if (roots->statics[i] && !(roots->statics[i] & 1))
      trace_edge(gc_edge(&roots->statics[i]), heap, trace_data);
  }
  /* FPPRT_UNTRACED=1 also reports the ROOT RANGES once: which ones the
   * collector actually walks, and how many slots each covers. Everything in
   * this hunt assumed the mutator's shadow stack is scanned in full; that is
   * worth PRINTING rather than assuming, because if it were not, every other
   * conclusion drawn from "the roots are clean" would be worthless. */
  {
    static int once = 0;
    if (!once && fpprt_untraced_()) {
      once = 1;
      fprintf(stderr, "ROOTRANGES nstatics=%zu nranges=%zu\n",
              roots->nstatics, roots->nranges);
      for (size_t r = 0; r < roots->nranges; r++)
        fprintf(stderr, "  range %zu base=0x%08x n=%zu\n", r,
                (unsigned)(uintptr_t)roots->ranges[r].base, roots->ranges[r].n);
    }
  }
  for (size_t r = 0; r < roots->nranges; r++) {
    uintptr_t *base = roots->ranges[r].base;
    /* DEBUG (FPPRT_ROOTCHECK=1): a range root that is not a plausible object
     * start — its header word must be an odd (tid<<1)|1 for a registered tid.
     * The wasm shadow stack is a RANGE, so a slot holding a raw scalar or a
     * non-heap address is traced as an edge and faults deep inside the
     * collector, where the backtrace names nothing. This prints the slot
     * INDEX (= shadow-stack depth) and the value before that happens. */
#ifdef __wasm__
    if (fpprt_rootcheck_())
      for (size_t i = 0; i < roots->ranges[r].n; i++) {
        uintptr_t v = base[i];
        if (!v || (v & 1)) continue;
        uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
        uintptr_t hdr = 0;
        if (v + sizeof(uintptr_t) <= lim) {
          hdr = *(uintptr_t *)v;
          if ((hdr & 1) && (hdr >> 1) < fpprt_ntypes_) continue;
        }
        fprintf(stderr,
                "BADROOT range=%zu slot=%zu at=0x%08x base=0x%08x n=%zu "
                "val=0x%08x hdr=0x%08x\n",
                r, i, (unsigned)(uintptr_t)&base[i], (unsigned)(uintptr_t)base,
                roots->ranges[r].n, (unsigned)v, (unsigned)hdr);
        abort();
      }
#endif
    /* PRECISE: a range slot is a heap pointer or an odd tagged scalar */
    for (size_t i = 0; i < roots->ranges[r].n; i++)
      if (base[i] && !(base[i] & 1))
        trace_edge(gc_edge(&base[i]), heap, trace_data);
  }
}

static inline void
gc_trace_mutator_pinned_roots(struct gc_mutator_roots *roots,
                              void (*trace_pinned)(struct gc_ref ref,
                                                   struct gc_heap *heap,
                                                   void *data),
                              void (*trace_ambiguous)(uintptr_t start,
                                                      uintptr_t end,
                                                      int possibly_interior,
                                                      struct gc_heap *heap,
                                                      void *data),
                              struct gc_heap *heap,
                              void *data) {}
static inline void
gc_trace_heap_pinned_roots(struct gc_heap_roots *roots,
                           void (*trace_pinned)(struct gc_ref ref,
                                                struct gc_heap *heap,
                                                void *data),
                           void (*trace_ambiguous)(uintptr_t start,
                                                   uintptr_t end,
                                                   int possibly_interior,
                                                   struct gc_heap *heap,
                                                   void *data),
                           struct gc_heap *heap,
                           void *data) {
  /* nothing is pinned by ambiguity: range roots are traced precisely */
}

/* ---- forwarding: the tag word, atomically when parallel ---------------- */

static inline uintptr_t gc_object_forwarded_nonatomic(struct gc_ref ref) {
  uintptr_t tag = *fpprt_tag_word_(ref);
  return (tag & 1) ? 0 : tag;
}
static inline void gc_object_forward_nonatomic(struct gc_ref ref,
                                               struct gc_ref new_ref) {
  *fpprt_tag_word_(ref) = gc_ref_value(new_ref);
}

static inline struct gc_atomic_forward
gc_atomic_forward_begin(struct gc_ref ref) {
  uintptr_t tag = gc_atomic_load(fpprt_tag_word_(ref));
  enum gc_forwarding_state state;
  if (tag == 0)
    state = GC_FORWARDING_STATE_BUSY;
  else if (tag & 1)
    state = GC_FORWARDING_STATE_NOT_FORWARDED;
  else
    state = GC_FORWARDING_STATE_FORWARDED;
  return (struct gc_atomic_forward){ ref, tag, state };
}

static inline int
gc_atomic_forward_retry_busy(struct gc_atomic_forward *fwd) {
  GC_ASSERT(fwd->state == GC_FORWARDING_STATE_BUSY);
  uintptr_t tag = gc_atomic_load(fpprt_tag_word_(fwd->ref));
  if (tag == 0)
    return 0;
  fwd->state = (tag & 1) ? GC_FORWARDING_STATE_NOT_FORWARDED
                         : GC_FORWARDING_STATE_FORWARDED;
  fwd->data = tag;
  return 1;
}

static inline void
gc_atomic_forward_acquire(struct gc_atomic_forward *fwd) {
  GC_ASSERT(fwd->state == GC_FORWARDING_STATE_NOT_FORWARDED);
  if (gc_atomic_cmpxchg_strong(fpprt_tag_word_(fwd->ref), &fwd->data, 0))
    fwd->state = GC_FORWARDING_STATE_ACQUIRED;
  else if (fwd->data == 0)
    fwd->state = GC_FORWARDING_STATE_BUSY;
  else {
    GC_ASSERT((fwd->data & 1) == 0);
    fwd->state = GC_FORWARDING_STATE_FORWARDED;
  }
}

static inline void
gc_atomic_forward_abort(struct gc_atomic_forward *fwd) {
  GC_ASSERT(fwd->state == GC_FORWARDING_STATE_ACQUIRED);
  gc_atomic_store(fpprt_tag_word_(fwd->ref), fwd->data);
  fwd->state = GC_FORWARDING_STATE_NOT_FORWARDED;
}

static inline size_t
gc_atomic_forward_object_size(struct gc_atomic_forward *fwd) {
  GC_ASSERT(fwd->state == GC_FORWARDING_STATE_ACQUIRED);
  return fpprt_object_size_(fwd->data, gc_ref_heap_object(fwd->ref));
}

static inline void
gc_atomic_forward_commit(struct gc_atomic_forward *fwd, struct gc_ref new_ref) {
  GC_ASSERT(fwd->state == GC_FORWARDING_STATE_ACQUIRED);
  *fpprt_tag_word_(new_ref) = fwd->data;
  gc_atomic_store(fpprt_tag_word_(fwd->ref), gc_ref_value(new_ref));
  fwd->state = GC_FORWARDING_STATE_FORWARDED;
}

static inline uintptr_t
gc_atomic_forward_address(struct gc_atomic_forward *fwd) {
  GC_ASSERT(fwd->state == GC_FORWARDING_STATE_FORWARDED);
  return fwd->data;
}

#endif /* FPPRT_EMBEDDER_H */
