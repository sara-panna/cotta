/* pn_rt.h -- Pipeline Notation v3.1 runtime (C11, GCC/Clang)
 *
 *  - every heap object is exactly one 64B cache line (Cell)
 *  - slab pages are 64KiB-aligned: page header = (ptr & ~65535)
 *  - SlabPage header = 2 cache lines: owner-only line / remote-return line
 *  - signed refcount: rc>0 thread-local (non-atomic), rc<0 shared (atomic)
 *  - Weizenbaum lazy freeing: rc==0 -> O(1) push to deferred list,
 *    children are released k at a time on the next alloc
 *  - Move-on-Unique: unique containers hand their fields over without RC traffic
 *  - reuse tokens (Perceus FBIP): unpack() of a unique cell yields the cell itself
 *  - fork-join pool: lanes are handed to an idle worker only; the argument graph
 *    is made shared (rc sign flip) at that moment, never otherwise
 */
#ifndef PN_RT_H
#define PN_RT_H
#define _GNU_SOURCE
#include <stdint.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdatomic.h>
#include <pthread.h>
#include <unistd.h>
#include <math.h>

typedef uint64_t V;

/* ---- value encoding -------------------------------------------------------
 * low bits: xx1 int(63bit) | 010 unit(0x02)/nil(0x0A) | 110 float32 immediate
 *           | 000 cell ptr | 100 sum ptr */
#define PN_INT(n)    ((V)((((uint64_t)(int64_t)(n)) << 1) | 1u))
#define PN_UNINT(v)  ((int64_t)(v) >> 1)
#define PN_UNIT      ((V)0x02)
#define PN_NIL       ((V)0x0A)
#define PN_FLT_BITS(b) ((((V)(uint32_t)(b)) << 3) | 6u)
#define PN_ISPTR(v)  (((v) & 3u) == 0u)
#define PN_ISSUM(v)  (((v) & 7u) == 4u)

enum { K_TUP = 1, K_CONS = 2, K_INJ = 3, K_CLO = 4 };

typedef struct Cell Cell;
struct Cell {
  union { int32_t rc; Cell *next; };   /* rc slot doubles as deferred-list link */
  uint8_t  kind;
  uint8_t  n;                          /* number of live V fields */
  uint16_t fn;                         /* closure: index into pn_fn_table */
  uint32_t tag;                        /* sum: 0 = up arm, 1 = down arm */
  V f[6];
};
_Static_assert(sizeof(Cell) == 64, "Cell must be exactly one cache line");

#define PN_PAGE_SIZE   65536u
#define PN_HDR_SIZE    128u
#define PN_CELLS_PER_PAGE ((PN_PAGE_SIZE - PN_HDR_SIZE) / 64u)
#define PN_DEFER_K     2             /* children batches released per alloc */

typedef struct Heap Heap;
typedef struct SlabPage {
  /* cache line 0: touched only by the owner thread */
  Cell *free_list;
  Cell *local_deferred;
  Heap *owner;
  struct SlabPage *next;
  char pad0[64 - 4 * sizeof(void *)];
  /* cache line 1: other threads return dead cells here (lock-free MPSC stack) */
  _Atomic(Cell *) remote_deferred;
  char pad1[64 - sizeof(void *)];
} SlabPage;
_Static_assert(sizeof(SlabPage) == PN_HDR_SIZE, "SlabPage header = 2 lines");
_Static_assert(offsetof(SlabPage, remote_deferred) == 64, "remote line separated");

struct Heap {
  SlabPage *pages;
  SlabPage *cur;
  size_t allocs, frees, npages;
  Heap *next_heap;
};

static _Thread_local Heap *pn_tl;
static Heap *pn_heaps;
static pthread_mutex_t pn_heaps_mu = PTHREAD_MUTEX_INITIALIZER;

static inline Cell *pn_cell(V v) { return (Cell *)(uintptr_t)(v & ~(V)7); }
static inline SlabPage *pn_page_of(Cell *c) {
  return (SlabPage *)((uintptr_t)c & ~(uintptr_t)(PN_PAGE_SIZE - 1));
}

/* ---- dead-cell handling (O(1)) -------------------------------------------- */
static inline void pn_free_dead(Cell *c) {
  SlabPage *p = pn_page_of(c);
  if (p->owner == pn_tl) {
    c->next = p->local_deferred; p->local_deferred = c;
  } else {
    Cell *old = atomic_load_explicit(&p->remote_deferred, memory_order_relaxed);
    do { c->next = old; }
    while (!atomic_compare_exchange_weak_explicit(&p->remote_deferred, &old, c,
             memory_order_release, memory_order_relaxed));
  }
}

/* ---- signed reference counting -------------------------------------------- */
static inline void pn_retain_cell(Cell *c) {
  if (__atomic_load_n(&c->rc, __ATOMIC_RELAXED) > 0) c->rc++;
  else __atomic_sub_fetch(&c->rc, 1, __ATOMIC_RELAXED);
}
static inline void pn_release_cell(Cell *c) {
  int32_t r = __atomic_load_n(&c->rc, __ATOMIC_RELAXED);
  if (r > 0) { if (r == 1) pn_free_dead(c); else c->rc = r - 1; }
  else if (__atomic_add_fetch(&c->rc, 1, __ATOMIC_ACQ_REL) == 0) pn_free_dead(c);
}
static inline int pn_unique(Cell *c) {
  int32_t r = __atomic_load_n(&c->rc, __ATOMIC_ACQUIRE);
  return r == 1 || r == -1;
}
static inline void pn_dup(V v)  { if (PN_ISPTR(v)) pn_retain_cell(pn_cell(v)); }
static inline void pn_drop(V v) { if (PN_ISPTR(v)) pn_release_cell(pn_cell(v)); }

static inline void pn_release_children(Cell *c) {
  for (unsigned i = 0; i < c->n; i++) pn_drop(c->f[i]);
}

/* ---- slab allocator -------------------------------------------------------- */
static void pn_new_page(Heap *h) {
  SlabPage *p = (SlabPage *)aligned_alloc(PN_PAGE_SIZE, PN_PAGE_SIZE);
  if (!p) { fputs("pn: out of memory\n", stderr); exit(1); }
  memset(p, 0, PN_HDR_SIZE);
  p->owner = h; p->next = h->pages; h->pages = p; h->cur = p; h->npages++;
  Cell *base = (Cell *)((char *)p + PN_HDR_SIZE);
  for (unsigned i = 0; i < PN_CELLS_PER_PAGE; i++)
    base[i].next = (i + 1 < PN_CELLS_PER_PAGE) ? &base[i + 1] : NULL;
  p->free_list = base;
}

static Heap *pn_heap_init(void) {
  Heap *h = (Heap *)calloc(1, sizeof(Heap));
  pthread_mutex_lock(&pn_heaps_mu);
  h->next_heap = pn_heaps; pn_heaps = h;
  pthread_mutex_unlock(&pn_heaps_mu);
  pn_tl = h;
  pn_new_page(h);
  return h;
}

/* pop up to K dead cells; release only their direct children; the first
 * one is recycled straight into the allocation that triggered the work */
static Cell *pn_take_deferred(Heap *h, SlabPage *p) {
  Cell *first = p->local_deferred; p->local_deferred = first->next;
  pn_release_children(first);
  for (int i = 1; i < PN_DEFER_K && p->local_deferred; i++) {
    Cell *d = p->local_deferred; p->local_deferred = d->next;
    pn_release_children(d);
    d->next = p->free_list; p->free_list = d; h->frees++;
  }
  h->frees++; h->allocs++;
  first->rc = 1;
  return first;
}

static Cell *pn_alloc(void);
static Cell *pn_alloc_slow(Heap *h) {
  for (;;) {
    SlabPage *p = h->cur;
    Cell *r = atomic_exchange_explicit(&p->remote_deferred, NULL, memory_order_acquire);
    if (r) { p->local_deferred = r; return pn_alloc(); }
    SlabPage *found = NULL;
    for (SlabPage *s = h->pages; s; s = s->next)
      if (s != p && (s->free_list || s->local_deferred ||
          atomic_load_explicit(&s->remote_deferred, memory_order_relaxed))) { found = s; break; }
    if (found) { h->cur = found; return pn_alloc(); }
    pn_new_page(h);
    return pn_alloc();
  }
}
static Cell *pn_alloc(void) {
  Heap *h = pn_tl;
  if (__builtin_expect(!h, 0)) h = pn_heap_init();
  SlabPage *p = h->cur;
  if (p->local_deferred) return pn_take_deferred(h, p);
  Cell *c = p->free_list;
  if (__builtin_expect(c != NULL, 1)) { p->free_list = c->next; h->allocs++; c->rc = 1; return c; }
  return pn_alloc_slow(h);
}

/* end-of-run: retire every pending dead cell (for leak accounting) */
static void pn_drain_all(void) {
  int changed;
  do {
    changed = 0;
    for (Heap *h = pn_heaps; h; h = h->next_heap)
      for (SlabPage *p = h->pages; p; p = p->next) {
        Cell *r = atomic_exchange_explicit(&p->remote_deferred, NULL, memory_order_acquire);
        while (r) { Cell *nx = r->next; r->next = p->local_deferred; p->local_deferred = r; r = nx; }
        while (p->local_deferred) {
          Cell *d = p->local_deferred; p->local_deferred = d->next;
          pn_release_children(d);
          d->next = p->free_list; p->free_list = d; h->frees++; changed = 1;
        }
      }
  } while (changed);
}

/* ---- constructors (tok = reuse token from an earlier unpack, or NULL) ------- */
static inline Cell *pn_mk(Cell *tok, uint8_t kind, uint8_t n) {
  Cell *c = tok ? tok : pn_alloc();
  c->rc = 1; c->kind = kind; c->n = n;
  return c;
}
static inline V pn_tup2(Cell *tok, V a, V b) {
  Cell *c = pn_mk(tok, K_TUP, 2); c->f[0] = a; c->f[1] = b; return (V)(uintptr_t)c;
}
static inline V pn_tupn(Cell *tok, int n, const V *fs) {
  Cell *c = pn_mk(tok, K_TUP, (uint8_t)n);
  for (int i = 0; i < n; i++) c->f[i] = fs[i];
  return (V)(uintptr_t)c;
}
static inline V pn_cons(Cell *tok, V h, V t) {
  Cell *c = pn_mk(tok, K_CONS, 2); c->f[0] = h; c->f[1] = t; return (V)(uintptr_t)c;
}
static inline V pn_inj(Cell *tok, uint32_t tag, V v) {
  Cell *c = pn_mk(tok, K_INJ, 1); c->tag = tag; c->f[0] = v; return (V)(uintptr_t)c | 4u;
}
static inline V pn_boxn(Cell *tok, int fn, int n, const V *caps) {
  Cell *c = pn_mk(tok, K_CLO, (uint8_t)n); c->fn = (uint16_t)fn;
  for (int i = 0; i < n; i++) c->f[i] = caps[i];
  return (V)(uintptr_t)c;
}
static inline int pn_truthy(V r) { return r != PN_INT(0); }
static inline V pn_mksense_cons(Cell *tok, V a) {
  return a == PN_NIL ? pn_inj(tok, 1, PN_UNIT) : pn_inj(tok, 0, a);
}
static inline V pn_mksense_nil(Cell *tok, V a) {
  return a == PN_NIL ? pn_inj(tok, 0, PN_UNIT) : pn_inj(tok, 1, a);
}
static inline V pn_mksense_test(Cell *tok, V r, V x) {
  return pn_inj(tok, pn_truthy(r) ? 0 : 1, x);
}

/* ---- destructors: Move-on-Unique ------------------------------------------ */
static inline V pn_proj(V a, int i) {
  Cell *c = pn_cell(a);
  V r = c->f[i];
  if (pn_unique(c)) {
    for (int j = 0; j < c->n; j++) if (j != i) pn_drop(c->f[j]);
    c->n = 0; pn_free_dead(c);
  } else { pn_dup(r); pn_release_cell(c); }
  return r;
}
/* take fields 0..w-1; unique -> cell becomes a reuse token (no RC traffic) */
static inline void pn_unpack(V a, V *out, int w, Cell **tok) {
  Cell *c = pn_cell(a);
  if (pn_unique(c)) {
    for (int i = 0; i < w; i++) out[i] = c->f[i];
    for (int i = w; i < c->n; i++) pn_drop(c->f[i]);
    *tok = c;
  } else {
    for (int i = 0; i < w; i++) { out[i] = c->f[i]; pn_dup(out[i]); }
    pn_release_cell(c);
    *tok = NULL;
  }
}
static inline void pn_drop_tok(Cell *k) { if (k) { k->n = 0; pn_free_dead(k); } }

static inline V pn_tocons(V a) {
  Cell *c = pn_cell(a);
  if (pn_unique(c)) { c->kind = K_CONS; return a; }
  V h = c->f[0], t = c->f[1]; pn_dup(h); pn_dup(t); pn_release_cell(c);
  return pn_cons(NULL, h, t);
}

typedef struct { V v; int tag; } PnS;
/* materialised sum -> (tag, payload).  A bundle with a sum lane is distributed:
 * (X | A +| B)  ==>  (X | A) +| (X | B)   (runtime form of the distributive law) */
static PnS pn_unbox(V a) {
  PnS s; Cell *c = pn_cell(a);
  if (PN_ISSUM(a)) {
    s.tag = (int)c->tag; s.v = c->f[0];
    if (pn_unique(c)) { c->n = 0; pn_free_dead(c); } else { pn_dup(s.v); pn_release_cell(c); }
    return s;
  }
  if (PN_ISPTR(a) && c->kind == K_TUP) {
    int j = -1;
    for (int i = 0; i < c->n; i++) if (PN_ISSUM(c->f[i])) { j = i; break; }
    if (j >= 0) {
      Cell *ic = pn_cell(c->f[j]); V payload = ic->f[0]; s.tag = (int)ic->tag;
      if (pn_unique(c)) {
        if (pn_unique(ic)) { ic->n = 0; pn_free_dead(ic); } else { pn_dup(payload); pn_release_cell(ic); }
        c->f[j] = payload; s.v = a; return s;
      }
      V fs[6];
      for (int i = 0; i < c->n; i++) { fs[i] = c->f[i]; if (i != j) pn_dup(fs[i]); }
      pn_dup(payload); fs[j] = payload;
      int n = c->n; pn_release_cell(c);
      s.v = pn_tupn(NULL, n, fs); return s;
    }
  }
  fputs("pn: branch applied to a non-sum value\n", stderr); exit(2);
}

extern V (*const pn_fn_table[])(V *);
static inline V pn_force(V cv) {            /* open a box: captured fields are moved (unique) or dup'ed */
  Cell *c = pn_cell(cv);
  unsigned fn = c->fn; int n = c->n; V caps[6];
  if (pn_unique(c)) { for (int i = 0; i < n; i++) caps[i] = c->f[i]; c->n = 0; pn_free_dead(c); }
  else { for (int i = 0; i < n; i++) { caps[i] = c->f[i]; pn_dup(caps[i]); } pn_release_cell(c); }
  return pn_fn_table[fn](caps);
}

/* ---- primitives --------------------------------------------------------------- */
#define PN_ADD(a,b) PN_INT((int64_t)((uint64_t)PN_UNINT(a) + (uint64_t)PN_UNINT(b)))
#define PN_SUB(a,b) PN_INT((int64_t)((uint64_t)PN_UNINT(a) - (uint64_t)PN_UNINT(b)))
#define PN_MUL(a,b) PN_INT((int64_t)((uint64_t)PN_UNINT(a) * (uint64_t)PN_UNINT(b)))
#define PN_EQ(a,b)  PN_INT(PN_UNINT(a) == PN_UNINT(b))
#define PN_NE(a,b)  PN_INT(PN_UNINT(a) != PN_UNINT(b))
#define PN_LT(a,b)  PN_INT(PN_UNINT(a) <  PN_UNINT(b))
#define PN_LE(a,b)  PN_INT(PN_UNINT(a) <= PN_UNINT(b))
#define PN_GT(a,b)  PN_INT(PN_UNINT(a) >  PN_UNINT(b))
#define PN_GE(a,b)  PN_INT(PN_UNINT(a) >= PN_UNINT(b))
static inline V PN_DIV(V a, V b) {
  int64_t d = PN_UNINT(b);
  if (!d) { fputs("pn: division by zero\n", stderr); exit(2); }
  return PN_INT(PN_UNINT(a) / d);
}
static inline V PN_MOD(V a, V b) {
  int64_t d = PN_UNINT(b);
  if (!d) { fputs("pn: modulo by zero\n", stderr); exit(2); }
  return PN_INT(PN_UNINT(a) % d);
}

static inline float pn_f(V v) { uint32_t b = (uint32_t)(v >> 3); float f; memcpy(&f, &b, 4); return f; }
static inline V pn_mkf(float f) { uint32_t b; memcpy(&b, &f, 4); return PN_FLT_BITS(b); }
#define PN_FADD(a,b) pn_mkf(pn_f(a) + pn_f(b))
#define PN_FSUB(a,b) pn_mkf(pn_f(a) - pn_f(b))
#define PN_FMUL(a,b) pn_mkf(pn_f(a) * pn_f(b))
#define PN_FDIV(a,b) pn_mkf(pn_f(a) / pn_f(b))
#define PN_FPOW(a,b) pn_mkf(powf(pn_f(a), pn_f(b)))
#define PN_FLT(a,b)  PN_INT(pn_f(a) <  pn_f(b))
#define PN_FGT(a,b)  PN_INT(pn_f(a) >  pn_f(b))
#define PN_FEQ(a,b)  PN_INT(pn_f(a) == pn_f(b))
#define PN_FSQRT(a)  pn_mkf(sqrtf(pn_f(a)))
#define PN_F2BITS(a) PN_INT((int64_t)(uint32_t)((a) >> 3))
#define PN_BITS2F(a) PN_FLT_BITS((uint32_t)PN_UNINT(a))
#define PN_SHR(a,b)  PN_INT(PN_UNINT(a) >> (PN_UNINT(b) & 63))
#define PN_SHL(a,b)  PN_INT((int64_t)((uint64_t)PN_UNINT(a) << (PN_UNINT(b) & 63)))
#define PN_AND(a,b)  PN_INT(pn_truthy(a) && pn_truthy(b))
#define PN_OR(a,b)   PN_INT(pn_truthy(a) || pn_truthy(b))

/* ---- lazy sharing: flip rc sign of everything reachable (iterative on last field) */
static void pn_share(V v) {
  while (PN_ISPTR(v)) {
    Cell *c = pn_cell(v);
    int32_t r = __atomic_load_n(&c->rc, __ATOMIC_RELAXED);   /* others may be releasing it */
    if (r < 0) return;                      /* already shared => descendants shared */
    c->rc = -r;
    int n = c->n; if (!n) return;
    for (int i = 0; i < n - 1; i++) pn_share(c->f[i]);
    v = c->f[n - 1];
  }
}

/* ---- printing ----------------------------------------------------------------- */
static void pn_print_rec(V v) {
  if (v & 1u) { printf("%lld", (long long)PN_UNINT(v)); return; }
  if (v == PN_UNIT) { fputs("()", stdout); return; }
  if (v == PN_NIL) { fputs("[]", stdout); return; }
  if ((v & 7u) == 6u) {
    char b[48]; snprintf(b, sizeof b, "%.9g", (double)pn_f(v));
    if (!strpbrk(b, ".eEn")) strcat(b, ".0");
    fputs(b, stdout); return;
  }
  Cell *c = pn_cell(v);
  if (PN_ISSUM(v)) { fputs(c->tag == 0 ? "inl(" : "inr(", stdout); pn_print_rec(c->f[0]); putchar(')'); return; }
  switch (c->kind) {
    case K_CONS: {
      putchar('['); int first = 1; V cur = v;
      while (PN_ISPTR(cur) && !PN_ISSUM(cur) && pn_cell(cur)->kind == K_CONS) {
        Cell *cc = pn_cell(cur);
        if (!first) fputs(", ", stdout);
        first = 0; pn_print_rec(cc->f[0]); cur = cc->f[1];
      }
      if (cur != PN_NIL) { fputs(" : ", stdout); pn_print_rec(cur); }
      putchar(']'); return;
    }
    case K_TUP:
      putchar('(');
      for (int i = 0; i < c->n; i++) { if (i) fputs(" | ", stdout); pn_print_rec(c->f[i]); }
      putchar(')'); return;
    default: fputs("<box>", stdout); return;
  }
}

/* ---- fork-join pool ------------------------------------------------------------ */
typedef struct PnTask {
  V (*fn)(V); V arg; V res;
  int spawned;                              /* written only by the spawner, before publication */
  int state;                                /* 1 queued, 2 running, 3 done  (guarded by pn_mu) */
  struct PnTask *next;
} PnTask;
static pthread_mutex_t pn_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t pn_cv_work = PTHREAD_COND_INITIALIZER, pn_cv_done = PTHREAD_COND_INITIALIZER;
static PnTask *pn_q_head, *pn_q_tail;
static atomic_int pn_idle, pn_qlen;
static int pn_stop, pn_nworkers;
static pthread_t pn_workers[256];
static size_t pn_spawned_tasks;

static void *pn_worker(void *unused) {
  (void)unused;
  pthread_mutex_lock(&pn_mu);
  for (;;) {
    while (!pn_q_head && !pn_stop) {
      atomic_fetch_add(&pn_idle, 1);
      pthread_cond_wait(&pn_cv_work, &pn_mu);
      atomic_fetch_sub(&pn_idle, 1);
    }
    if (!pn_q_head) break;
    PnTask *t = pn_q_head; pn_q_head = t->next; if (!pn_q_head) pn_q_tail = NULL;
    atomic_fetch_sub(&pn_qlen, 1);
    t->state = 2;
    pthread_mutex_unlock(&pn_mu);
    V r = t->fn(t->arg);
    pthread_mutex_lock(&pn_mu);
    t->res = r; t->state = 3;
    pthread_cond_broadcast(&pn_cv_done);
  }
  pthread_mutex_unlock(&pn_mu);
  return NULL;
}
/* consumes arg.  Hand the lane to a worker only if one is idle. */
static void pn_spawn(PnTask *t, V (*fn)(V), V arg) {
  t->fn = fn; t->arg = arg; t->res = 0; t->spawned = 0; t->state = 0; t->next = NULL;
  if (pn_nworkers > 0 &&
      atomic_load_explicit(&pn_idle, memory_order_relaxed) >
      atomic_load_explicit(&pn_qlen, memory_order_relaxed)) {
    pn_share(arg);                           /* lazy sharing: only now rc turns atomic */
    pthread_mutex_lock(&pn_mu);
    t->spawned = 1; t->state = 1;
    if (pn_q_tail) pn_q_tail->next = t; else pn_q_head = t;
    pn_q_tail = t; atomic_fetch_add(&pn_qlen, 1); pn_spawned_tasks++;
    pthread_cond_signal(&pn_cv_work);
    pthread_mutex_unlock(&pn_mu);
  }
}
static V pn_join(PnTask *t) {
  if (!t->spawned) return t->fn(t->arg);     /* never handed over: run inline */
  pthread_mutex_lock(&pn_mu);
  if (t->state == 1) {                       /* nobody took it: run it ourselves */
    PnTask *prev = NULL, *cur = pn_q_head;
    while (cur && cur != t) { prev = cur; cur = cur->next; }
    if (prev) prev->next = t->next; else pn_q_head = t->next;
    if (pn_q_tail == t) pn_q_tail = prev;
    atomic_fetch_sub(&pn_qlen, 1);
    t->state = 2;
    pthread_mutex_unlock(&pn_mu);
    return t->fn(t->arg);
  }
  while (t->state != 3) pthread_cond_wait(&pn_cv_done, &pn_mu);
  pthread_mutex_unlock(&pn_mu);
  return t->res;
}

#ifndef PN_DEFAULT_THREADS
#define PN_DEFAULT_THREADS 0
#endif
static void pn_pool_start(void) {
  int n = PN_DEFAULT_THREADS;
  const char *e = getenv("PN_THREADS");
  if (e) n = atoi(e);
  if (n < 0) { long c = sysconf(_SC_NPROCESSORS_ONLN); n = c > 0 ? (int)c : 1; }
  int w = n - 1; if (w < 0) w = 0; if (w > 255) w = 255;
  pthread_attr_t at; pthread_attr_init(&at); pthread_attr_setstacksize(&at, (size_t)256 << 20);
  for (int i = 0; i < w; i++)
    if (pthread_create(&pn_workers[pn_nworkers], &at, pn_worker, NULL) == 0) pn_nworkers++;
}
static void pn_pool_stop(void) {
  pthread_mutex_lock(&pn_mu); pn_stop = 1; pthread_cond_broadcast(&pn_cv_work); pthread_mutex_unlock(&pn_mu);
  for (int i = 0; i < pn_nworkers; i++) pthread_join(pn_workers[i], NULL);
}

/* ---- entry --------------------------------------------------------------------- */
typedef V (*PnEntry)(V);
static PnEntry pn_entry_g;
static void *pn_main_thread(void *unused) {
  (void)unused;
  V r = pn_entry_g(PN_UNIT);
  pn_print_rec(r); putchar('\n'); fflush(stdout);
  pn_drop(r);
  return NULL;
}
static int pn_run(PnEntry e) {
  pn_entry_g = e;
  pn_pool_start();
  pthread_attr_t at; pthread_attr_init(&at);
  size_t sz = (size_t)1 << 30; pthread_t th; int rc;
  for (;;) {                                  /* big stack: naive recursion stays safe */
    pthread_attr_setstacksize(&at, sz);
    rc = pthread_create(&th, &at, pn_main_thread, NULL);
    if (rc == 0 || sz <= ((size_t)8 << 20)) break;
    sz >>= 1;
  }
  if (rc) pn_main_thread(NULL); else pthread_join(th, NULL);
  pn_pool_stop();
  if (getenv("PN_STATS")) {
    pn_drain_all();
    size_t a = 0, f = 0, p = 0;
    for (Heap *h = pn_heaps; h; h = h->next_heap) { a += h->allocs; f += h->frees; p += h->npages; }
    fprintf(stderr, "pn: allocs=%zu frees=%zu live=%lld pages=%zu workers=%d offloaded=%zu\n",
            a, f, (long long)a - (long long)f, p, pn_nworkers, pn_spawned_tasks);
  }
  return 0;
}
#endif /* PN_RT_H */
