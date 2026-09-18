/* Exports for a hand-emitted wasm mutator that imports fpprt's memory.
 * The mutator cannot touch fpprt's thread-local top-frame or the static
 * inline typeid read, so expose them as real functions. Frame structs are
 * built by the mutator in shared linear memory; we just splice the list. */
#include "fpprt.h"
#include <stdint.h>
#include <stdlib.h>   /* getenv */
#include <string.h>   /* strlen */
#include <stdio.h>    /* fprintf (FPP_MATCHDBG) */

/* THE DEBUG FLAGS, SETTABLE FROM THE HOST.
 *
 * Every diagnostic in this runtime is read out of `getenv`, which works under
 * wasmtime (`--env`) and is DEAD in a browser: the reactor is built --no-entry,
 * so libc never initialises `environ` and the WASI environ hooks are never even
 * called. The effect was that FPPRT_ROOTCHECK, FPPRT_UNTRACED, FPPRT_HEAPAUDIT,
 * FPPRT_POISON and FPP_GC_LOG were all permanently inert in exactly the place
 * the hard GC bugs live — fpp.dom and fpp.rendering fail in the browser, and
 * none of the tools could be pointed at them.
 *
 * So the flags are also a MASK the host can set before `_start`. The env
 * variables still work where they work; this is an additional source, ORed in,
 * so nothing that reads a flag has to know where it came from. */
static uint32_t g_dbg_mask = 0;
void fpprt_set_dbg_mask(uint32_t m) { g_dbg_mask = m; }
uint32_t fpprt_dbg_mask_(void) { return g_dbg_mask; }

/* push a frame the mutator has already laid out in memory at `f`
 * (prev/nslots/slots/npods/pods filled in), making it the new top. */
void fpprt_frame_push(struct fpprt_frame *f) {
  f->prev = fpprt_top_frame;
  fpprt_top_frame = f;
}
void fpprt_frame_pop(struct fpprt_frame *f) { fpprt_top_frame = f->prev; }

uint32_t fpprt_tid_of(fpprt_ref o) { return (uint32_t)((*(uintptr_t *)o) >> 1); }
/* sizes so the mutator can lay out frame structs without guessing ABI */
uint32_t fpprt_sizeof_frame(void) { return (uint32_t)sizeof(struct fpprt_frame); }
uint32_t fpprt_sizeof_pod(void)   { return (uint32_t)sizeof(struct fpprt_frame_pod); }

/* scalar-arg wrapper: struct-by-value across the wasm boundary is ABI-
 * fragile, so the mutator passes fields and we assemble the struct here. */
void fpprt_register_type_s(uint32_t tid, uint32_t size, uint32_t kind,
                           uint32_t nrefs, const uint32_t *refoffs,
                           const char *name) {
  struct fpprt_type t = { size, kind, nrefs, refoffs, name };
  fpprt_register_type(tid, t);
}

/* Root table for a hand-emitted wasm mutator: its module globals holding heap
 * pointers (constant strings, the print scratch buffer) live in THIS array,
 * which sits in fpprt's stable static memory — so a moving collection scans and
 * UPDATES the slots, and the mutator reads current addresses back. Slot 0 is
 * the scratch buffer; 1.. are string constants. */
#define FPPRT_WASM_NROOTS 2097152
static fpprt_ref g_wasm_roots[FPPRT_WASM_NROOTS];
uint32_t fpprt_wasm_roots_base(void) { return (uint32_t)(uintptr_t)g_wasm_roots; }
void fpprt_wasm_roots_register(uint32_t n) { fpprt_add_static_roots(g_wasm_roots, n); }

/* The STRUCT-RETURN stack. A by-value struct result is written through a
 * destination on a raw region the collector never scans, and that region has
 * to be memory NOBODY else owns. It used to be carved out of the mutator's
 * own address space at a compile-time constant — which, once the reactor is
 * merged in, lands in the MIDDLE of g_wasm_roots above: every struct return
 * wrote its fields over root slots, and the collector then traced a double's
 * bit pattern as a pointer. So it lives here, beside the other regions the
 * mutator asks the runtime for. Grows DOWN from the top. */
#define FPPRT_WASM_SSTACK_BYTES (1u << 20)
static uint8_t g_wasm_sstack[FPPRT_WASM_SSTACK_BYTES];
uint32_t fpprt_wasm_sstack_top(void) {
  return (uint32_t)(uintptr_t)(g_wasm_sstack + FPPRT_WASM_SSTACK_BYTES);
}
uint32_t fpprt_wasm_sstack_base(void) { return (uint32_t)(uintptr_t)g_wasm_sstack; }

/* ENVIRONMENT VARIABLES. The wasm-hosted compiler could not read one:
 * `System.Environment.GetEnvironmentVariable` has no implementation there, so
 * it answered null and every env-gated pass silently did nothing in stage-1.
 * That is why the fixpoint could not validate one — stage-0 read the variable
 * and stage-1 did not, and the byte mismatch meant nothing.
 *
 * WASI gives the reactor a real environment, so libc's getenv is all it takes.
 * The name arrives as UTF-16 in linear memory (ptr = first char, n = chars);
 * env names are ASCII, so the low byte of each is the name. The value is
 * handed back a byte at a time rather than copied, which keeps the mutator
 * from having to own a buffer. */
#define FPPRT_ENV_NAME_MAX 1024
static char g_env_name[FPPRT_ENV_NAME_MAX];
static const char *g_env_val;

int32_t fpprt_env_get(uint32_t ptr, uint32_t n) {
  if (n >= FPPRT_ENV_NAME_MAX) return -1;
  const uint16_t *src = (const uint16_t *)(uintptr_t)ptr;
  for (uint32_t i = 0; i < n; i++) g_env_name[i] = (char)(src[i] & 0xFF);
  g_env_name[n] = 0;
  g_env_val = getenv(g_env_name);
  if (!g_env_val) return -1;
  return (int32_t)strlen(g_env_val);
}

uint32_t fpprt_env_byte(uint32_t i) {
  return g_env_val ? (uint32_t)(uint8_t)g_env_val[i] : 0u;
}

/* tid -> TYPE DESCRIPTOR table for the wasm-linear backend: the object header
 * holds (tid<<1)|1 for the collector, and this maps that to the address of the
 * type's descriptor in the pool below. It replaces a tid -> class-id table:
 * the class id is now one FIELD of the descriptor rather than its own side
 * table, which is the point of PLAN-TYPEINFO — one source per type, not one
 * table per question about it.
 *
 * One entry per interned SHAPE. A large program interns thousands (the
 * adaptive port passes 4100), and writing past the end silently corrupted
 * whatever followed while the shapes that fell off the end read descriptor 0 —
 * a vtable dispatch through the wrong row. The mutator refuses to emit a
 * program with more shapes than this. */
#define FPPRT_WASM_NTIDS 65536
static uint32_t g_ti_of_tid[FPPRT_WASM_NTIDS];
uint32_t fpprt_wasm_tiidx_base(void) { return (uint32_t)(uintptr_t)g_ti_of_tid; }

/* THE TYPE DESCRIPTORS themselves: a flat pool of words, one record per type
 * plus the classes' method rows, written by the mutator at startup and never
 * again. Not the collected heap: a descriptor is identified by its ADDRESS,
 * threaded into generic code as the value witness for a type parameter and
 * stored inside other descriptors, and an address only stays valid if the
 * thing never moves. It is also metadata, not data — the collector has no
 * business tracing it.
 *
 * ALLOCATED, not a fixed array. It was a static array of a size picked from
 * the self-hosting compiler's ~44k words, and the adaptive port promptly
 * needed 1.1M: the method rows are dense (one word per dispatch slot, and the
 * slot count grows with the program's interface methods), so no constant is
 * the right one. The mutator knows the exact size at compile time and asks
 * for it. */
static uint32_t *g_typeinfo;
uint32_t fpprt_wasm_typeinfo_alloc(uint32_t nwords) {
  g_typeinfo = (uint32_t *)calloc(nwords ? nwords : 1u, sizeof(uint32_t));
  return (uint32_t)(uintptr_t)g_typeinfo;
}

/* ref-offset maps for FK_STRUCT shapes: a flat pool of uint32 byte-offsets. A
 * shape registered as FK_STRUCT points its `refoffs` at a slice here; the
 * collector reads these to trace ONLY the pointer words, so raw scalar words
 * (an unboxed int/bool in a tuple or union payload) are correctly skipped.
 * Static, never moves — the type table stores a raw pointer into it. */
#define FPPRT_WASM_NREFOFFS 65536
static uint32_t g_refoffs[FPPRT_WASM_NREFOFFS];
uint32_t fpprt_wasm_refoffs_base(void) { return (uint32_t)(uintptr_t)g_refoffs; }

/* (the separate value-witness pool lived here. A witness was always describing
 * a type — the one actually in the slot — so each is now a descriptor in the
 * pool above, and the generic ABI passes a descriptor pointer.) */

/* Does the collector SCAN byte-offset `off` of an object of type `tid`?
 * The mutator asks this for a pattern binder whose static type it cannot
 * resolve (a desugar lost it): the binder's value was loaded from a slot the
 * collector already classifies, so the OBJECT's own scan map is the ground
 * truth for whether that value is a pointer (root it) or a raw scalar
 * (never root it). Mirrors gc_trace_object's dispatch. */
struct fpprt_type_intern {
  uint32_t size; uint32_t kind; uint32_t nrefs;
  const uint32_t *refoffs; const char *name;
};
extern struct fpprt_type_intern *fpprt_types_;
extern uint32_t fpprt_ntypes_;

/* DEBUG (FPP_CONSCHECK builds): WILL THE COLLECTOR FOLLOW THIS SLOT?
 *
 * The store checks used to validate every store, so a raw int written to a
 * slot the compiler correctly knows is raw tripped them — a four-line correct
 * program aborted, and the false positive masked every real finding after it.
 * The only claim worth testing is the collector's own, so ask the table the
 * collector reads rather than guessing from the value. */
int fpprt_slot_is_ref(uint32_t obj, uint32_t byteoff) {
  if (!obj || (obj & 1)) return 0;
  uintptr_t tag = *(uintptr_t *)(uintptr_t)obj;
  if (!(tag & 1) || (tag >> 1) >= fpprt_ntypes_) return 0;
  struct fpprt_type_intern *t = &fpprt_types_[tag >> 1];
  if (t->kind == 0u /* STRUCT */) {
    for (uint32_t i = 0; i < t->nrefs; i++)
      if (t->refoffs[i] == byteoff) return 1;
    return 0;
  }
  if (t->kind == 5u /* TAGGED */)
    return byteoff / sizeof(uintptr_t) >= t->nrefs;
  return 0;
}

/* FPP_MATCHDBG: report a value the mutator is about to trap on, with
 * everything the collector knows about it. A match that falls through its
 * last clause means the scrutinee's class id matched no case — which is
 * either an UNMAPPED tid (cid reads 0) or a STALE pointer whose header is a
 * forwarding word. The two want opposite investigations, and `unreachable`
 * alone cannot tell them apart. Takes the value and a site id. */
void fpprt_dbgval(uint32_t v, uint32_t site) {
  if (!v) { fprintf(stderr, "DBGVAL site=%u NULL\n", site); return; }
  if (v & 1) { fprintf(stderr, "DBGVAL site=%u raw=%u\n", site, v >> 1); return; }
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if ((uintptr_t)v + sizeof(uintptr_t) > lim) {
    fprintf(stderr, "DBGVAL site=%u ptr=0x%08x OUT-OF-MEMORY\n", site, v);
    return;
  }
  uintptr_t tag = *(uintptr_t *)(uintptr_t)v;
  if (!(tag & 1) || (tag >> 1) >= fpprt_ntypes_) {
    /* WHICH KIND OF NOT-AN-OBJECT? A copying collector overwrites a moved
     * object's header with its NEW address, so an even header that itself
     * names a live object means this reference is STALE — the value moved and
     * this copy of the pointer was never updated. An even header that names
     * nothing means the word was never a pointer at all: a raw scalar riding
     * the uniform path, which is a completely different bug with a completely
     * different fix. Reporting both as "not an object" hid that distinction
     * for the whole hunt. */
    const char *what = "GARBAGE (never a pointer?)";
    if (tag && !(tag & 1) && (uintptr_t)tag + sizeof(uintptr_t) <= lim) {
      uintptr_t t2 = *(uintptr_t *)tag;
      if ((t2 & 1) && (t2 >> 1) < fpprt_ntypes_) {
        struct fpprt_type_intern *ft = &fpprt_types_[t2 >> 1];
        fprintf(stderr,
                "DBGVAL site=%u ptr=0x%08x FORWARDED to 0x%08x <%s>\n",
                site, v, (unsigned)tag, ft->name ? ft->name : "?");
        return;
      }
    }
    fprintf(stderr, "DBGVAL site=%u ptr=0x%08x hdr=0x%08x %s\n",
            site, v, (unsigned)tag, what);
    return;
  }
  struct fpprt_type_intern *t = &fpprt_types_[tag >> 1];
  fprintf(stderr, "DBGVAL site=%u ptr=0x%08x tid=%u <%s> kind=%u w1=0x%08x\n",
          site, v, (unsigned)(tag >> 1), t->name ? t->name : "?",
          (unsigned)t->kind, (unsigned)*(uintptr_t *)((uintptr_t)v + 4));
}

/* FPP_ARGCHK: report a value ONLY when it is already broken — non-null, even
 * (so it claims to be a pointer) and not a registered object. Quiet otherwise,
 * so every function on a path can be instrumented and the FIRST line names the
 * earliest one that already held the stale pointer. `unreachable` names only
 * the last. */
/* is this word an address of RUNTIME-OWNED metadata rather than a heap object?
 * A shadow-stack slot address, a witness (a descriptor in the typeinfo pool)
 * and the struct-return stack all ride ordinary word registers, and none of
 * them is a heap pointer — checking them as if they were is pure noise, and it
 * buried the real reports under thousands of lines. */
static int fpprt_is_meta_(uint32_t v) {
  uintptr_t a = (uintptr_t)v;
  if (a >= (uintptr_t)g_wasm_roots
      && a < (uintptr_t)g_wasm_roots + sizeof(g_wasm_roots)) return 1;
  if (a >= (uintptr_t)g_wasm_sstack
      && a < (uintptr_t)g_wasm_sstack + sizeof(g_wasm_sstack)) return 1;
  if (a >= (uintptr_t)g_ti_of_tid
      && a < (uintptr_t)g_ti_of_tid + sizeof(g_ti_of_tid)) return 1;
  if (a >= (uintptr_t)g_refoffs
      && a < (uintptr_t)g_refoffs + sizeof(g_refoffs)) return 1;
  /* the descriptor pool has no recorded length here; it is one calloc and
   * every witness points inside it, so anything at or above its base that is
   * not a heap object is metadata */
  if (g_typeinfo && a >= (uintptr_t)g_typeinfo) return 1;
  return 0;
}

/* FPP_HASHCHK: the value `hashv` is about to TRUST as an object.
 *
 * `fpprt_chkval` below reports only the copying collector's stale signature —
 * a header that is itself a live object — which says nothing under mmc, where
 * a dead object is not forwarded anywhere. This reports the other shape: an
 * even, in-memory word whose header is not a plausible `(tid<<1)|1`. That is
 * exactly what `hashv` dereferences before it faults, so it names the value
 * and the garbage it read instead of leaving a wasm offset.
 *
 * It WILL also fire for a large even raw scalar riding a uniform word, which
 * is a legitimate value `hashv` answers for itself — so read the output as a
 * list of candidates, not as a list of bugs. The `$sp` argument is printed
 * beside it: a shadow stack that has run past its registered range is the
 * other way this word could be garbage. */
void fpprt_chkobj(uint32_t v, uint32_t site, uint32_t sp) {
  if (!v || (v & 1)) return;
  if (fpprt_is_meta_(v)) return;
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if ((uintptr_t)v + sizeof(uintptr_t) > lim) {
    fprintf(stderr, "CHKOBJ site=%u ptr=0x%08x sp=%u OUT-OF-MEMORY\n",
            site, v, sp);
    return;
  }
  uintptr_t tag = *(uintptr_t *)(uintptr_t)v;
  if ((tag & 1) && (tag >> 1) < fpprt_ntypes_) return;   /* a live object */
  fprintf(stderr, "CHKOBJ site=%u ptr=0x%08x hdr=0x%08x sp=%u ntypes=%u\n",
          site, v, (unsigned)tag, sp, (unsigned)fpprt_ntypes_);
}

void fpprt_chkval(uint32_t v, uint32_t site) {
  /* small evens are RAW SCALARS riding a uniform word, not broken pointers */
  if (v < (1u << 20) || (v & 1)) return;
  if (fpprt_is_meta_(v)) return;
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if ((uintptr_t)v + sizeof(uintptr_t) > lim) {
    fprintf(stderr, "CHKVAL site=%u ptr=0x%08x OUT-OF-MEMORY\n", site, v);
    return;
  }
  uintptr_t tag = *(uintptr_t *)(uintptr_t)v;
  if ((tag & 1) && (tag >> 1) < fpprt_ntypes_) return;   /* a live object */
  /* ONLY THE DEFINITE SIGNATURE. "Not an object" also describes every large
   * even RAW SCALAR riding a uniform word, and over a whole-program run those
   * bury the real finding completely. A STALE reference under a copying
   * collector has a precise shape: the header is the object's NEW address, and
   * THAT is a live object. Nothing else is reported. */
  if (!tag || (tag & 1) || (uintptr_t)tag + sizeof(uintptr_t) > lim) return;
  uintptr_t t2 = *(uintptr_t *)tag;
  if (!(t2 & 1) || (t2 >> 1) >= fpprt_ntypes_) return;
  fprintf(stderr, "CHKVAL site=%u ptr=0x%08x FORWARDED to 0x%08x <%s>\n",
          site, v, (unsigned)tag,
          fpprt_types_[t2 >> 1].name ? fpprt_types_[t2 >> 1].name : "?");
}

/* FPP_LOADCHK: a FIELD read that hands back a forwarded pointer, where the
 * COLLECTOR ITSELF says that slot holds a pointer.
 *
 * Checking the loaded word alone is useless: most fields are raw scalars, and a
 * hash code or a large int lands on a forwarded object often enough to bury
 * every real finding (SetLeaf's `hash : uint32` was the whole-program run's
 * first "finding"). The object's own scan map is the ground truth for whether
 * a slot is an edge — `fpprt_slot_is_ref` is the same table the tracer reads —
 * so ask it, and report only a slot the collector believes it traced that
 * nevertheless still points at a moved object. That combination cannot be a
 * coincidence and cannot be correct. */
void fpprt_chkfield(uint32_t base, uint32_t off, uint32_t v, uint32_t site) {
  /* ASK THE SCAN MAP FIRST. `fpprt_slot_is_ref` requires `base` to be even,
   * non-null and to carry a registered header — so it validates the HOLDER as a
   * real object before it answers anything about the slot. That is what kills
   * the interior-pointer noise: an array element store is `arr + 4*i + ARRHDR`,
   * whose "header" is a neighbouring element, and checking the value first let
   * those through. Holder-is-an-object AND slot-is-an-edge AND value-is-
   * forwarded cannot be a coincidence and cannot be correct. */
  if (!fpprt_slot_is_ref(base, off)) return;
  if (!v || (v & 1) || v < (1u << 20)) return;
  if (fpprt_is_meta_(v)) return;
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if ((uintptr_t)v > lim - sizeof(uintptr_t)) return;
  uintptr_t tag = *(uintptr_t *)(uintptr_t)v;
  if ((tag & 1) && (tag >> 1) < fpprt_ntypes_) return;      /* a live object */
  if (!tag || (tag & 1) || (uintptr_t)tag > lim - sizeof(uintptr_t)) return;
  uintptr_t t2 = *(uintptr_t *)tag;
  if (!(t2 & 1) || (t2 >> 1) >= fpprt_ntypes_) return;      /* not forwarded */
  uintptr_t btag = *(uintptr_t *)(uintptr_t)base;
  fprintf(stderr,
          "CHKFIELD site=%u holder=0x%08x tid=%u off=%u val=0x%08x FORWARDED to 0x%08x\n",
          site, base, (unsigned)(btag >> 1), off, v, (unsigned)tag);
}

/* FPP_FLDCHK on a GENERIC field: a field declared `'K` has no static kind, so
 * its slot's ref-ness is a runtime fact the WITNESS decided at construction.
 * Report a forwarded value there, and say what the collector believes about the
 * slot — that is the whole question:
 *
 *   traced=1  the shape says pointer and the tracer still did not update it
 *             -> the collector reached this object by some path that skipped it
 *   traced=0  the shape says RAW, so the slot was never traced at all
 *             -> the witness called a reference a scalar at construction time
 *
 * The two want opposite fixes, and nothing printed so far has separated them. */
void fpprt_chkgenfield(uint32_t base, uint32_t off, uint32_t v, uint32_t site) {
  /* IS THE HOLDER ITSELF STALE? A slot the collector scans (traced=1) that
   * nevertheless holds a moved pointer has only two explanations, and they are
   * opposite: the holder was traced and the collector failed to update it (a
   * collector bug), or the holder is a STALE COPY nobody traced, whose payload
   * is simply its old contents (a rooting bug, one level up). Reporting the
   * payload alone cannot tell them apart — and for a mutable field, whose
   * holder is a CELL reached through another pointer, that is exactly the
   * question. */
  {
    uintptr_t lim0 = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
    if (base && !(base & 1) && !fpprt_is_meta_(base)
        && (uintptr_t)base <= lim0 - sizeof(uintptr_t)) {
      uintptr_t bt = *(uintptr_t *)(uintptr_t)base;
      if (!(bt & 1) || (bt >> 1) >= fpprt_ntypes_) {
        if (bt && !(bt & 1) && (uintptr_t)bt <= lim0 - sizeof(uintptr_t)) {
          uintptr_t b2 = *(uintptr_t *)bt;
          if ((b2 & 1) && (b2 >> 1) < fpprt_ntypes_) {
            fprintf(stderr,
                    "CHKHOLDER site=%u holder=0x%08x is ITSELF FORWARDED to 0x%08x\n",
                    site, base, (unsigned)bt);
            return;
          }
        }
      }
    }
  }
  if (!v || (v & 1) || v < (1u << 20)) return;
  if (fpprt_is_meta_(v)) return;
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if ((uintptr_t)v > lim - sizeof(uintptr_t)) return;
  uintptr_t tag = *(uintptr_t *)(uintptr_t)v;
  if ((tag & 1) && (tag >> 1) < fpprt_ntypes_) return;     /* a live object */
  if (!tag || (tag & 1) || (uintptr_t)tag > lim - sizeof(uintptr_t)) return;
  uintptr_t t2 = *(uintptr_t *)tag;
  if (!(t2 & 1) || (t2 >> 1) >= fpprt_ntypes_) return;     /* not forwarded */
  uintptr_t btag = *(uintptr_t *)(uintptr_t)base;
  fprintf(stderr,
          "CHKGEN site=%u holder=0x%08x tid=%u off=%u traced=%d val=0x%08x "
          "FORWARDED to 0x%08x\n",
          site, base, (unsigned)(btag >> 1), off,
          fpprt_slot_is_ref(base, off), v, (unsigned)tag);
}

/* FPP_CELLCHK2: a RAW cell is being created with a POINTER in it.
 *
 * A cell's shape is fixed when it is built: the raw form registers with NO ref
 * offsets, so its payload is never traced and never updated. That is correct
 * for a mutable int and catastrophic for a reference — and invisible to every
 * other check, because the cell POINTER itself is a properly traced field, so
 * field, root and shape audits all read clean while the value inside rots. */
void fpprt_chkrawcell(uint32_t v, uint32_t site) {
  if (!v || (v & 1) || v < (1u << 20)) return;
  if (fpprt_is_meta_(v)) return;
  uintptr_t lim = (uintptr_t)__builtin_wasm_memory_size(0) * 65536u;
  if ((uintptr_t)v > lim - sizeof(uintptr_t)) return;
  uintptr_t tag = *(uintptr_t *)(uintptr_t)v;
  if (!(tag & 1) || (tag >> 1) >= fpprt_ntypes_) return;   /* not an object */
  fprintf(stderr, "RAWCELL site=%u val=0x%08x is a LIVE OBJECT <%s>\n",
          site, v,
          fpprt_types_[tag >> 1].name ? fpprt_types_[tag >> 1].name : "?");
}

/* FPP_MATCHDBG: report a VALUE WITNESS (a type descriptor) the mutator is
 * about to decide a representation from. Words are TIW_SIZE, TIW_ALIGN,
 * TIW_REFMASK, TIW_CMPKIND, TIW_TYID, TIW_KIND, TIW_SCALARKIND, TIW_CID. A
 * witness that calls a reference type raw is why a pointer goes unrooted. */
void fpprt_dbgwit(uint32_t wit, uint32_t site) {
  if (!wit) { fprintf(stderr, "DBGWIT site=%u NULL\n", site); return; }
  const uint32_t *w = (const uint32_t *)(uintptr_t)wit;
  fprintf(stderr,
          "DBGWIT site=%u at=0x%08x size=%u refmask=%u tyid=%u kind=%u cid=%u\n",
          site, wit, w[0], w[2], w[4], w[5], w[7]);
}

uint32_t fpprt_tid_scans(uint32_t tid, uint32_t off) {
  if (tid >= fpprt_ntypes_) return 1; /* unknown: conservatively a pointer */
  struct fpprt_type_intern *t = &fpprt_types_[tid];
  switch (t->kind) {
  case FPPRT_KIND_STRUCT:
    for (uint32_t i = 0; i < t->nrefs; i++)
      if (t->refoffs[i] == off) return 1;
    return 0;
  case FPPRT_KIND_TAGGED:
    /* scans all words from the first-payload index (t->nrefs); the value
     * itself must still be even+nonzero, which the caller's push preserves */
    return (off / 4) >= t->nrefs;
  case FPPRT_KIND_REF_ARRAY:
    return off >= 8;
  default: /* scalar arrays, pod arrays' scalar prefix, ephemerons */
    return 0;
  }
}

/* FPPRT_HEAPAUDIT=1: after the world restarts, walk EVERY live object in
 * tospace and check every slot the collector claims to trace. A slot still
 * naming the region just evacuated is an edge the collector MISSED — the one
 * question that separates "the collector lost it" from "the mutator wrote it
 * afterwards", and the only way to ask it is to walk the heap.
 *
 * It reports its COVERAGE, not just its findings: a silent auditor that walked
 * nothing looks exactly like a clean heap, and this hunt was misled twice by a
 * check that could not fire. */
/* opaque here on purpose: this file has no business including the collector's
 * headers, and the two symbols are only ever passed straight through */
extern void gc_dbg_tospace(void *heap, uintptr_t *base, uintptr_t *hp,
                           uintptr_t *fbase, uintptr_t *fsize)
    __attribute__((weak));
extern void *gc_mutator_heap(void *mutator);
extern void *fpprt_mutator_(void);
extern size_t fpprt_object_size_pub_(uintptr_t tag, void *obj);

void fpprt_heap_audit_hook(void) {
  static int on = -1;
  if (on < 0) { const char *s = getenv("FPPRT_HEAPAUDIT"); on = (s && *s == '1');
                if (!on && (g_dbg_mask & 4u)) on = 1; }
  if (!on || !gc_dbg_tospace) return;
  uintptr_t base = 0, hp = 0, fbase = 0, fsize = 0;
  gc_dbg_tospace(gc_mutator_heap(fpprt_mutator_()), &base, &hp, &fbase, &fsize);
  size_t bad = 0, objs = 0;
  uintptr_t p = base;
  while (p + sizeof(uintptr_t) <= hp) {
    uintptr_t tag = *(uintptr_t *)p;
    if (!(tag & 1) || (tag >> 1) >= fpprt_ntypes_) break;   /* lost the walk */
    size_t sz = fpprt_object_size_pub_(tag, (void *)p);
    if (!sz) break;
    objs++;
    uint32_t nw = (uint32_t)(sz / sizeof(uintptr_t));
    for (uint32_t w = 1; w < nw; w++) {
      uint32_t off = w * (uint32_t)sizeof(uintptr_t);
      if (!fpprt_slot_is_ref((uint32_t)p, off)) continue;
      uintptr_t v = *(uintptr_t *)(p + off);
      if (!v || (v & 1)) continue;
      if (v - fbase < fsize) {           /* still names the evacuated region */
        if (bad < 8)
          fprintf(stderr,
                  "HEAPAUDIT MISSED holder=0x%08x tid=%zu off=%u val=0x%08x\n",
                  (unsigned)p, (size_t)(tag >> 1), (unsigned)off, (unsigned)v);
        bad++;
      }
    }
    p += (sz + 7) & ~(uintptr_t)7;
  }
  fprintf(stderr, "HEAPAUDIT objs=%zu bad=%zu walked=%u of %u bytes\n",
          objs, bad, (unsigned)(p - base), (unsigned)(hp - base));
  fflush(stderr);
}
