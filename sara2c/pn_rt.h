/* pn_rt.h -- sara2c のランタイム (ISO C23)
 *
 * 値はすべてヒープ上の pn_obj で、参照カウントで解放する。
 *   - 変数を使うときは pn_dup、使い終わったら pn_drop。
 *   - 関数に渡した引数と、関数が返す値は「所有」している(受け取った側が drop する)。
 *   - 末尾呼び出しはトランポリンで行うので、末尾再帰はスタックを積まない。
 *   - 定数と unit / 1 番目の構成子 () / 2 番目の構成子 () は不滅(rc = PN_IMMORTAL)で、dup / drop は何もしない。
 * 値の約束は stage0 のインタプリタ(core.ml)と同じ:
 *   和のタグは構成子の位置(1 始まり)。0 はどのタグでもない。
 *   比較の結果などは、1 番目(成り立つ。Up)か 2 番目(成り立たない。Down)。
 *   リストは和ではなく、配列の一部を指す見方(PN_LIST)。(:)? で聞いたときだけ Up (先頭 | 残り) か Down () になる。
 */
#ifndef PN_RT_H
#define PN_RT_H

/* PN_LIB: ライブラリとして出力したとき(sara2c --lib)。生成した .c が、この見出しの前で定義する。
   main を持たず、公開した関数を外(Haskell など)から呼ぶ。そのため:
   - 実行時エラーで exit しない。呼び出しの入口に戻り(longjmp)、その呼び出しで確保した値を全部解放して、エラーを返す。
   - 呼び出しの状態(末尾呼び出しの受け渡し、数え上げ)は thread_local。どのスレッドからでも同時に呼べる。
   - 大域の定義の値は、最初の呼び出しで 1 回だけ作り(pthread_once)、そのあとは不滅にして、読むだけにする。
   - スタックは、足りなくなったらヒープから継ぎ足し(下の「スタックの継ぎ足し」)、上限に届いたらエラーにする(シグナルは使わない)。 */
#ifdef PN_LIB
#  define _GNU_SOURCE 1  /* pthread_getattr_np */
/* ThreadSanitizer は longjmp を見張って、呼び出しの記録を巻き戻す。_FORTIFY_SOURCE(Ubuntu などの gcc の既定)だと
   longjmp が __longjmp_chk になり、TSan に見えずに記録だけが積もって、エラーを繰り返すうちに TSan が落ちる */
#  if defined(__SANITIZE_THREAD__)
#    undef _FORTIFY_SOURCE
#  elif defined(__has_feature)
#    if __has_feature(thread_sanitizer)
#      undef _FORTIFY_SOURCE
#    endif
#  endif
#endif
#define _XOPEN_SOURCE 700  /* sigaltstack など */

#include <inttypes.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if __has_include(<stdckdint.h>)
#  include <stdckdint.h>
#else
#  define ckd_add(r, a, b) __builtin_add_overflow((a), (b), (r))
#  define ckd_sub(r, a, b) __builtin_sub_overflow((a), (b), (r))
#  define ckd_mul(r, a, b) __builtin_mul_overflow((a), (b), (r))
#endif

#ifdef PN_LIB
#  include <pthread.h>
#  include <setjmp.h>
#  include <stdatomic.h>
#  define PN_TLS thread_local
/* スタックを継ぎ足す(下の「スタックの継ぎ足し」)。いまは glibc の ucontext で切り替える。ほかでは、床で止めるだけ */
#  if defined(__linux__) && defined(__GLIBC__) && !defined(PN_NO_GROW)
#    define PN_HAVE_GROW 1
#    include <sys/mman.h>
#    include <ucontext.h>
#  endif
#  if defined(__has_feature)
#    if __has_feature(thread_sanitizer)
#      define PN_TSAN 1
#    endif
#    if __has_feature(address_sanitizer)
#      define PN_ASAN 1
#    endif
#  endif
#  if defined(__SANITIZE_THREAD__)
#    define PN_TSAN 1
#  endif
#  if defined(__SANITIZE_ADDRESS__)
#    define PN_ASAN 1
#  endif
#  if defined(PN_HAVE_GROW) && defined(PN_TSAN)
#    include <sanitizer/tsan_interface.h>
#  endif
#  if defined(PN_HAVE_GROW) && defined(PN_ASAN)
#    include <sanitizer/common_interface_defs.h>
#  endif
#else
#  define PN_TLS
#endif

#if !defined(PN_LIB) && (defined(__unix__) || defined(__APPLE__))
#  include <signal.h>
#  include <sys/resource.h>
#  include <unistd.h>
#  define PN_HAVE_SIGALTSTACK 1
#endif

/* C23: 基底型を指定した enum。clang 18 でも通る */
enum : uint32_t { PN_IMMORTAL = UINT32_MAX };

/* 使わない関数があっても警告しない */
#define PN_API [[maybe_unused]] static

typedef struct pn_obj pn_obj;
typedef pn_obj *pn_val;
/* clo は呼ばれた関数自身(借用)、arg は引数(所有) */
typedef pn_val (*pn_fn)(pn_obj *clo, pn_val arg);

/* 和の番号(1 始まり)とタグから構成子の名前。生成するコードの main が埋める。0 は和のない値 */
static const char *const *pn_sum_names[256];
enum : uint8_t { PN_SUM_1 = 1 };  /* 最初の和(標準の二択)。比較の結果と (:)? の答えはこの和 */

/* 和の構成子のタグは、位置(1 始まり)。値は core.ml の tag1 / tag2 と同じ。名前(Up など)は、生成するコードが付ける */
enum : uint8_t { PN_TAG_INVALID = 0, PN_TAG_1 = 1, PN_TAG_2 = 2 };

/* () は 0 個の組(PN_TUPLE で n = 0)。「ない」専用の種類は持たない */
/* リストは、共有できる配列 PN_BUF の一部を指す見方 PN_LIST(下の「リスト」) */
enum pn_kind : uint8_t { PN_INT, PN_STR, PN_TUPLE, PN_INJECT, PN_FUN, PN_LIST, PN_BUF, PN_CHAR };

struct pn_obj {
  uint32_t rc;
  enum pn_kind kind;
  uint8_t tag;   /* PN_INJECT: タグ(その和の中の位置) */
  uint8_t sum;   /* PN_INJECT: 和の番号。構成子の正体は(和の番号, タグ)。分岐でも確かめる */
  uint32_t n;    /* PN_TUPLE / PN_INJECT / PN_FUN: f の個数。PN_STR: バイト数。PN_LIST: 長さ。PN_BUF: 容量 */
  union {
    int64_t i;   /* PN_INT。PN_CHAR: Unicode のスカラ値。PN_LIST: 配列の中の始まり。PN_BUF: 持っている要素の始まり(lo) */
    pn_fn fn;    /* PN_FUN */
  } u;
  pn_val f[];    /* PN_STR では UTF-8 のバイト列(NUL 終端)として使う */
};

static_assert(sizeof(void *) >= 4, "pointer size");

static PN_TLS uint64_t pn_allocs;
static PN_TLS uint64_t pn_frees;
static pn_val pn_unit;
static pn_val pn_tag1_unit; /* 1 番目の構成子 () */
static pn_val pn_tag2_unit; /* 2 番目の構成子 () */
static pn_val pn_nil;       /* 空のリスト <>(配列を持たない) */

#ifdef PN_LIB
/* 呼び出しの入口(生成した公開関数)が setjmp した所と、エラーのメッセージ(UTF-8)。スレッドごと */
static PN_TLS jmp_buf *pn_jmp;
static PN_TLS char pn_err_msg[512];

/* s を、UTF-8 の字の途中で切らずに、cap バイト(NUL を含む)までに写す */
PN_API void pn_copy_msg(char *dst, size_t cap, const char *s) {
  if (cap == 0) return;
  size_t n = strlen(s);
  if (n >= cap) {
    n = cap - 1;
    while (n > 0 && ((unsigned char)s[n] & 0xC0) == 0x80) n--;
  }
  memcpy(dst, s, n);
  dst[n] = '\0';
}
#endif

[[noreturn]] static void pn_fail(const char *msg) {
#ifdef PN_LIB
  pn_copy_msg(pn_err_msg, sizeof pn_err_msg, msg);
  longjmp(*pn_jmp, 1);
#else
  fflush(stdout);
  fprintf(stderr, "実行時エラー: %s\n", msg);
  exit(1);
#endif
}

#ifdef PN_LIB
/* ライブラリでは、値の前に見えない見出しを置いて、生きている値をスレッドごとの連結リストにつなぐ。
   エラーで入口に戻ったとき、その呼び出しで確保して、まだ解放していない値を、これでたどって全部解放する */
typedef struct pn_link pn_link;
struct pn_link {
  alignas(max_align_t) pn_link *prev; /* 見出しの後ろの値が、malloc と同じ境界にそろうように */
  pn_link *next;
};
static PN_TLS pn_link *pn_live;

PN_API void *pn_raw_alloc(size_t size) {
  pn_link *h = malloc(sizeof(pn_link) + size);
  if (h == nullptr) return nullptr;
  h->prev = nullptr;
  h->next = pn_live;
  if (pn_live != nullptr) pn_live->prev = h;
  pn_live = h;
  return h + 1;
}

PN_API void pn_raw_free(pn_val o) {
  pn_link *h = (pn_link *)(void *)o - 1;
  if (h->prev != nullptr) h->prev->next = h->next; else pn_live = h->next;
  if (h->next != nullptr) h->next->prev = h->prev;
  free(h);
}
#else
#  define pn_raw_alloc malloc
#  define pn_raw_free free
#endif

PN_API pn_val pn_alloc(enum pn_kind kind, size_t extra) {
  pn_val o = pn_raw_alloc(sizeof(pn_obj) + extra);
  if (o == nullptr) pn_fail("メモリが足りません");
  o->rc = 1;
  o->kind = kind;
  o->tag = 0;
  o->sum = 0;
  o->n = 0;
  o->u.i = 0;
  pn_allocs++;
  return o;
}

PN_API pn_val pn_immortal(pn_val v) {
  v->rc = PN_IMMORTAL;
  pn_allocs--; /* 解放されないので live には数えない */
  return v;
}

PN_API inline pn_val pn_dup(pn_val v) {
  if (v->rc != PN_IMMORTAL) v->rc++;
  return v;
}

/* 子を持つ値は、明示的なスタックで解放する(長いリストでも再帰しない) */
PN_API void pn_free(pn_val v) {
  pn_val small[32];
  pn_val *stack = small;
  size_t cap = 32, top = 0;
  stack[top++] = v;
  while (top > 0) {
    pn_val o = stack[--top];
    /* 子は f[from .. to)。配列は、持っている要素 f[lo .. 容量) だけ */
    uint32_t from = 0, to = 0;
    if (o->kind == PN_TUPLE || o->kind == PN_INJECT || o->kind == PN_FUN) to = o->n;
    else if (o->kind == PN_LIST) to = o->f[0] != nullptr ? 1 : 0;
    else if (o->kind == PN_BUF) from = (uint32_t)o->u.i, to = o->n;
    {
      for (uint32_t i = from; i < to; i++) {
        pn_val c = o->f[i];
        if (c->rc == PN_IMMORTAL) continue;
        if (--c->rc == 0) {
          if (top == cap) {
            cap *= 2;
            if (stack == small) {
              stack = malloc(cap * sizeof *stack);
              if (stack == nullptr) pn_fail("メモリが足りません");
              memcpy(stack, small, top * sizeof *stack);
            } else {
              stack = realloc(stack, cap * sizeof *stack);
              if (stack == nullptr) pn_fail("メモリが足りません");
            }
          }
          stack[top++] = c;
        }
      }
    }
    pn_raw_free(o);
    pn_frees++;
  }
  if (stack != small) free(stack);
}

PN_API inline void pn_drop(pn_val v) {
  if (v->rc == PN_IMMORTAL) return;
  if (--v->rc == 0) pn_free(v);
}

/* ---- 構築 ---- */

/* 小さな整数(木の高さ、0、1、2 など、よく出る値)は、起動時に作った不滅の値を使い回す。
   確保も参照カウントも要らない。範囲は [PN_SMALL_LO, PN_SMALL_HI] */
#define PN_SMALL_LO (-16)
#define PN_SMALL_HI 1023
static pn_val pn_small_ints[PN_SMALL_HI - PN_SMALL_LO + 1];

PN_API pn_val pn_int(int64_t i) {
  if (i >= PN_SMALL_LO && i <= PN_SMALL_HI) return pn_small_ints[i - PN_SMALL_LO];
  pn_val o = pn_alloc(PN_INT, 0);
  o->u.i = i;
  return o;
}

PN_API pn_val pn_char(int64_t c) {
  pn_val o = pn_alloc(PN_CHAR, 0);
  o->u.i = c;
  return o;
}

/* xs の所有権はタプルへ移る */
PN_API pn_val pn_tuple(uint32_t n, pn_val *xs) {
  pn_val o = pn_alloc(PN_TUPLE, n * sizeof(pn_val));
  o->n = n;
  for (uint32_t i = 0; i < n; i++) o->f[i] = xs[i];
  return o;
}

PN_API pn_val pn_inject(uint8_t sum, uint8_t tag, pn_val payload) {
  pn_val o = pn_alloc(PN_INJECT, sizeof(pn_val));
  o->sum = sum;
  o->tag = tag;
  o->n = 1;
  o->f[0] = payload;
  return o;
}

/* caps の所有権はクロージャへ移る */
PN_API pn_val pn_closure(pn_fn fn, uint32_t n, pn_val *caps) {
  pn_val o = pn_alloc(PN_FUN, n * sizeof(pn_val));
  o->u.fn = fn;
  o->n = n;
  for (uint32_t i = 0; i < n; i++) o->f[i] = caps[i];
  return o;
}

/* ---- 定数(不滅) ---- */

PN_API pn_val pn_const_int(int64_t i) {
  if (i >= PN_SMALL_LO && i <= PN_SMALL_HI) return pn_small_ints[i - PN_SMALL_LO]; /* もう不滅 */
  return pn_immortal(pn_int(i));
}
PN_API pn_val pn_const_char(int64_t c) { return pn_immortal(pn_char(c)); }

PN_API pn_val pn_const_str(const char *s, size_t len) {
  if (len > UINT32_MAX) pn_fail("文字列が長すぎます");
  pn_val o = pn_alloc(PN_STR, len + 1);
  o->n = (uint32_t)len;
  memcpy((char *)o->f, s, len);
  ((char *)o->f)[len] = '\0';
  return pn_immortal(o);
}

PN_API inline const char *pn_str_data(pn_val v) { return (const char *)v->f; }

/* ---- 分岐と射影 ---- */

PN_API inline uint8_t pn_tag(pn_val v) {
  if (v->kind != PN_INJECT) pn_fail("タグのない値は分岐できません");
  return v->tag;
}

/* 分岐の前に、値がその和の構成子かを確かめる。色.Red と 形.Circle はどちらもタグ 1 なので、
   和の番号を見ないと別の型の値で別の枝が動いてしまう */
PN_API inline void pn_check_sum(pn_val v, uint8_t sum) {
  if (v->kind != PN_INJECT) pn_fail("タグのない値は分岐できません");
  if (v->sum != sum) pn_fail("合う枝がありません");
}

/* 値 v(借用)が、和 sum の構成子 tag か。別の和の構成子が並ぶ分岐と、else のある分岐で使う */
PN_API inline bool pn_is(pn_val v, uint8_t sum, uint8_t tag) { return v->sum == sum && v->tag == tag; }

/* 借用。タグを持つ値 v が drop される前に dup すること */
PN_API inline pn_val pn_payload(pn_val v) { return v->f[0]; }

/* 番号 i は 1 始まり(① が 1) */
PN_API pn_val pn_proj(pn_val t, uint32_t i) {
  if (t->kind != PN_TUPLE || i < 1 || i > t->n) pn_fail("射影できません");
  pn_val r = pn_dup(t->f[i - 1]);
  pn_drop(t);
  return r;
}

/* 束を開く: t -> (x | y) |-> 。成分の数が名前の数と違えば止まる */
PN_API void pn_open_check(pn_val t, uint32_t n) {
  if (t->kind != PN_TUPLE) pn_fail("束でない値は開けません");
  if (t->n != n) {
    char msg[128];
    snprintf(msg, sizeof msg, "束の成分の数が合いません: %u つの名前で、%u つの束を開こうとしました",
             (unsigned)n, (unsigned)t->n);
    pn_fail(msg);
  }
}

/* 借用。束 t が drop される前に dup すること。番号 i は 1 始まり */
PN_API inline pn_val pn_field(pn_val t, uint32_t i) { return t->f[i - 1]; }

/* ---- リスト ----
   リストは有限で、全部が一度にある(和ではない。横の積)。共有できる配列 PN_BUF の一部を指す見方 PN_LIST で持つ。
   - PN_BUF: n は容量、u.i は lo。f[lo .. n) の要素を 1 つずつ所有する。先頭に足すので、後ろから詰める。
   - PN_LIST: n は長さ、u.i は配列の中の始まり、f[0] は配列(所有)。空のリストは不滅の pn_nil だけ(配列なし)。
   - (:)? は見方の始まりをずらすだけ。見方と配列の持ち主が 1 人なら、要素を写さずに移す。
   - (:) は、見方と配列の持ち主が 1 人なら、前の余白に書き込む(余白がなければ倍に広げる)。共有されていれば写す。 */

PN_API pn_val pn_buf(uint32_t cap) {
  if (cap > (UINT32_MAX - sizeof(pn_obj)) / sizeof(pn_val)) pn_fail("リストが長すぎます");
  pn_val b = pn_alloc(PN_BUF, (size_t)cap * sizeof(pn_val));
  b->n = cap;
  b->u.i = cap; /* まだ何も持たない */
  return b;
}

PN_API pn_val pn_view(pn_val buf, uint32_t start, uint32_t len) {
  pn_val v = pn_alloc(PN_LIST, sizeof(pn_val));
  v->f[0] = buf;
  v->u.i = start;
  v->n = len;
  return v;
}

/* 借用。i は 0 始まり */
PN_API inline pn_val pn_list_at(pn_val v, uint32_t i) { return v->f[0]->f[v->u.i + i]; }

/* 持ち主が 1 人の配列で、見方の手前にある(もうだれも見ない)要素を手放す */
PN_API void pn_buf_trim(pn_val buf, uint32_t start) {
  for (uint32_t i = (uint32_t)buf->u.i; i < start; i++) pn_drop(buf->f[i]);
  if ((uint32_t)buf->u.i < start) buf->u.i = start;
}

/* <a, b, c>。xs の所有権はリストへ移る */
PN_API pn_val pn_list(uint32_t n, pn_val *xs) {
  if (n == 0) return pn_nil;
  pn_val b = pn_buf(n);
  for (uint32_t i = 0; i < n; i++) b->f[i] = xs[i];
  b->u.i = 0;
  return pn_view(b, 0, n);
}

/* (h | t) -> (:)。h と t の所有権を受け取る */
PN_API pn_val pn_cons(pn_val h, pn_val t) {
  if (t->kind != PN_LIST) pn_fail("(:) の残りがリストではありません");
  uint32_t len = t->n;
  if (len == 0) {
    pn_val b = pn_buf(4);
    b->f[3] = h;
    b->u.i = 3;
    return pn_view(b, 3, 1);
  }
  if (len == UINT32_MAX) pn_fail("リストが長すぎます");
  pn_val buf = t->f[0];
  uint32_t s = (uint32_t)t->u.i;
  if (t->rc == 1 && buf->rc == 1) {
    pn_buf_trim(buf, s);
    if (s == 0) {
      /* 余白がないので、倍に広げて後ろに寄せる(要素は写さずに移す) */
      uint32_t used = buf->n - s;
      uint32_t cap = used > (UINT32_MAX - 4) / 2 ? UINT32_MAX : used * 2 + 4;
      pn_val nb = pn_buf(cap);
      uint32_t lo = cap - used;
      memcpy(nb->f + lo, buf->f + s, (size_t)used * sizeof(pn_val));
      nb->u.i = lo;
      buf->u.i = buf->n; /* 古い配列はもう何も持たない */
      pn_drop(buf);
      t->f[0] = buf = nb;
      s = lo;
    }
    buf->f[s - 1] = h;
    buf->u.i = s - 1;
    t->u.i = s - 1;
    t->n = len + 1;
    return t;
  }
  uint32_t cap = len > (UINT32_MAX - 5) / 2 ? UINT32_MAX : len * 2 + 4;
  pn_val nb = pn_buf(cap);
  uint32_t lo = cap - len - 1;
  nb->f[lo] = h;
  for (uint32_t i = 0; i < len; i++) nb->f[lo + 1 + i] = pn_dup(buf->f[s + i]);
  nb->u.i = lo;
  pn_drop(t);
  return pn_view(nb, lo, len + 1);
}

/* 空でないか(借用)。リストでなければ止まる */
PN_API bool pn_list_nonempty(pn_val v) {
  if (v->kind != PN_LIST) pn_fail("(:)? はリストにだけ聞けます");
  return v->n > 0;
}

/* 空でないリスト xs(所有)を、先頭 *h と残り *rest(どちらも所有)に分ける */
PN_API void pn_uncons_split(pn_val xs, pn_val *h, pn_val *rest) {
  pn_val buf = xs->f[0];
  uint32_t s = (uint32_t)xs->u.i, len = xs->n;
  if (xs->rc == 1) {
    if (buf->rc == 1) {
      pn_buf_trim(buf, s);
      *h = buf->f[s]; /* 移す */
      buf->u.i = s + 1;
    } else *h = pn_dup(buf->f[s]);
    if (len == 1) {
      pn_drop(xs);
      *rest = pn_nil;
    } else {
      xs->u.i = s + 1;
      xs->n = len - 1;
      *rest = xs;
    }
    return;
  }
  *h = pn_dup(buf->f[s]);
  *rest = len == 1 ? pn_nil : pn_view(pn_dup(buf), s + 1, len - 1);
  pn_drop(xs);
}

/* 空でないリスト xs(所有)から、束 (先頭 | 残り) */
PN_API pn_val pn_uncons_pair(pn_val xs) {
  pn_val hr[2];
  pn_uncons_split(xs, &hr[0], &hr[1]);
  return pn_tuple(2, hr);
}


/* ---- 呼び出し ---- */

#define PN_TAILCALL ((pn_val)1)

static PN_TLS pn_val pn_tail_f;
static PN_TLS pn_val pn_tail_a;

/* 直接呼び(下の pn_direct)の末尾呼び出しが、渡す値を置く所。pn_tail_f が nullptr のとき、これを使う */
#define PN_MAX_DIRECT 8
static PN_TLS pn_fn pn_tail_dfn;
static PN_TLS uint32_t pn_tail_dnc;
static PN_TLS pn_val pn_tail_dcaps[PN_MAX_DIRECT];

#ifdef PN_LIB
/* スタックの床。これより下(スタックは下へ伸びる)へ行く呼び出しは、スタックを継ぎ足すか(PN_HAVE_GROW)、あふれる前に止める。
   スレッドごとに、最初の呼び出しで決める。継ぎ足した切れ端の上では、その切れ端の床になる */
static PN_TLS uintptr_t pn_stack_floor;
PN_API inline bool pn_stack_low(void) { return (uintptr_t)__builtin_frame_address(0) < pn_stack_floor; }
PN_API pn_val pn_grow_apply(pn_val f, pn_val a);
PN_API pn_val pn_grow_direct(pn_fn fn, uint32_t nc, pn_val *caps, pn_val a);
#  if defined(PN_HAVE_GROW) && defined(PN_TSAN)
/* ThreadSanitizer は、スレッド(ファイバー)ごとの呼び出しの記録が 6 万 5 千段ほどまでしか持てない。
   そこで TSan のときは、スタックの残りに加えて、入れ子の深さでも切れ端を継ぎ足す(切れ端ごとに TSan のファイバーを作る) */
static PN_TLS uint32_t pn_tsan_depth;
#    define PN_TSAN_MAX_DEPTH 4096
#    define pn_depth_low() (pn_tsan_depth > PN_TSAN_MAX_DEPTH)
#    define pn_depth_in() (pn_tsan_depth++)
#    define pn_depth_out() (pn_tsan_depth--)
#    define pn_depth_reset() (pn_tsan_depth = 0)
#  endif
#else
#  define pn_stack_low() false
#  define pn_grow_apply(f, a) (f)
#  define pn_grow_direct(fn, nc, caps, a) (a)
#endif
#ifndef pn_depth_low
#  define pn_depth_low() false
#  define pn_depth_in() ((void)0)
#  define pn_depth_out() ((void)0)
#  define pn_depth_reset() ((void)0)
#endif

/* 関数の末尾で return する。呼び出しは pn_apply のループが行う */
PN_API inline pn_val pn_tailcall(pn_val f, pn_val a) {
  pn_tail_f = f;
  pn_tail_a = a;
  return PN_TAILCALL;
}

/* 引数がそろった大域の関数の末尾呼び出し。中間のクロージャを作らず、内側の関数 fn と、
   それが pn_take で取る値 caps[0 .. nc) と、最後の引数 a を、そのまま pn_apply のループへ渡す */
PN_API inline pn_val pn_tailcall_direct(pn_fn fn, uint32_t nc, pn_val *caps, pn_val a) {
  pn_tail_f = nullptr;
  pn_tail_dfn = fn;
  pn_tail_dnc = nc;
  for (uint32_t i = 0; i < nc; i++) pn_tail_dcaps[i] = caps[i];
  pn_tail_a = a;
  return PN_TAILCALL;
}

/* 関数の本体が、捕まえた i 番目の値を自分のものにする。関数を持っているのが呼び出しだけ(rc が 1)なら、
   呼んだあとすぐ捨てられるので、写さずに移す(あとに () を置いておく)。共有されていれば dup する。
   こうしないと、rev acc のように捕まえて渡し続ける値が、いつも共有に見えて、リストを毎回写すことになる */
PN_API inline pn_val pn_take(pn_obj *clo, uint32_t i) {
  if (clo->rc == 1) {
    pn_val v = clo->f[i];
    clo->f[i] = pn_unit;
    return v;
  }
  return pn_dup(clo->f[i]);
}

/* 内側の関数 fn を、捕まえる値 caps[0 .. nc) と最後の引数 a で、クロージャを作らずに 1 回呼ぶ。
   fn が pn_take で取る入れ物は、スタックの上の仮のクロージャ(rc は 1 なので、値は移される)。
   fn が取らなかった値は、呼んだあとに捨てる。結果が PN_TAILCALL のままのこともある */
PN_API pn_val pn_direct_run(pn_fn fn, uint32_t nc, pn_val *caps, pn_val a) {
  union { pn_obj o; unsigned char raw[sizeof(pn_obj) + PN_MAX_DIRECT * sizeof(pn_val)]; } cl;
  cl.o.rc = 1;
  cl.o.kind = PN_FUN;
  cl.o.tag = 0;
  cl.o.sum = 0;
  cl.o.n = nc;
  cl.o.u.fn = fn;
  for (uint32_t i = 0; i < nc; i++) cl.o.f[i] = caps[i];
  pn_val r = fn(&cl.o, a);
  for (uint32_t i = 0; i < nc; i++) pn_drop(cl.o.f[i]);
  return r;
}

/* f と a の所有権を受け取る。f が nullptr なら、pn_tailcall_direct が置いた値で直接呼ぶ */
PN_API pn_val pn_apply(pn_val f, pn_val a) {
  if (pn_stack_low() || pn_depth_low()) return pn_grow_apply(f, a);
  pn_depth_in();
  for (;;) {
    pn_val r;
    if (f == nullptr) {
      r = pn_direct_run(pn_tail_dfn, pn_tail_dnc, pn_tail_dcaps, a);
    } else {
      if (f->kind != PN_FUN) pn_fail("関数でない値を呼びました");
      r = f->u.fn(f, a);
      pn_drop(f);
    }
    if (r != PN_TAILCALL) {
      pn_depth_out();
      return r;
    }
    f = pn_tail_f;
    a = pn_tail_a;
  }
}

/* 引数がそろった大域の関数を、中間のクロージャを作らずに呼ぶ(pn_apply を引数の数だけ重ねる代わり) */
PN_API pn_val pn_direct(pn_fn fn, uint32_t nc, pn_val *caps, pn_val a) {
  if (pn_stack_low() || pn_depth_low()) return pn_grow_direct(fn, nc, caps, a);
  pn_depth_in();
  pn_val r = pn_direct_run(fn, nc, caps, a);
  pn_depth_out();
  if (r != PN_TAILCALL) return r;
  return pn_apply(pn_tail_f, pn_tail_a);
}

#ifdef PN_LIB
/* ---- スタックの継ぎ足し ----
   ライブラリは呼んだ側のスレッドのスタックで動く。末尾でない再帰が深くなって床に届いたら、
   ヒープ(mmap)から新しいスタックの切れ端を取り、その上で呼び出しを続ける。戻ったら切れ端を返す。
   生成するコードは変わらない(pn_apply と pn_direct の入口で、床を見るだけ)。深さは、切れ端の合計(PN_STACK_MAX)まで。
   - エラー(pn_fail)は、切れ端の入口でいったん受け止め、元のスタックへ戻ってから、そこでもう一度投げる。
     スタックをまたいで longjmp しないので、切れ端を 1 つずつ返しながら、公開関数の入口まで戻れる。
   - ThreadSanitizer と AddressSanitizer には、切り替えを知らせる(ファイバーの API)。 */
#  ifndef PN_STACK_MAX
#    define PN_STACK_MAX ((size_t)256 * 1024 * 1024) /* 継ぎ足す切れ端の合計。プログラムにしたときの上限と同じ */
#  endif
#  ifndef PN_SEG_SIZE
#    define PN_SEG_SIZE ((size_t)1024 * 1024) /* 切れ端 1 つの大きさ(いちばん下の 1 ページは番兵) */
#  endif
#  define PN_SEG_MARGIN ((uintptr_t)64 * 1024) /* 切れ端の床の余白。床を見ない C の関数(エラーの文面づくりなど)の分 */

#  ifdef PN_HAVE_GROW
static PN_TLS size_t pn_stack_grown; /* いま使っている切れ端の合計 */

/* 切れ端は、それぞれ 1 つのコルーチン。最初に使うときに makecontext し、入口の関数はループで頼みを待つ。
   使い終わっても文脈を捨てずに取っておくので、次からは swapcontext だけで行き来する
   (TSan のファイバーも、切れ端と同じだけ生きる。作っては捨てると、TSan の記録の領域が足りなくなる) */
/* 切れ端への頼み。呼ぶ側のスタックに置くので小さく保つ(ucontext_t は 1KB ほどある) */
typedef struct {
  int kind; /* 0: pn_apply(f, a)、1: pn_direct(fn, nc, caps, a) */
  pn_val f, a, r;
  pn_fn fn;
  uint32_t nc;
  pn_val *caps;
  bool failed;
} pn_grow_req;

typedef struct pn_seg pn_seg;
struct pn_seg {
  pn_seg *next_spare;  /* 取っておく切れ端のつながり */
  unsigned char *base; /* mmap した先頭(番兵のページを含む) */
  ucontext_t ctx;      /* 切れ端の上の文脈 */
  ucontext_t back;     /* 戻り先(頼んだ側) */
  pn_grow_req *rq;     /* いまの頼み */
#    ifdef PN_TSAN
  void *fiber, *caller_fiber;
#    endif
#    ifdef PN_ASAN
  void *fake;          /* 切れ端の側の、ASan の偽のスタック */
  void *caller_fake;   /* 頼んだ側の */
  const void *caller_bottom;
  size_t caller_size;
#    endif
};

#    ifndef PN_SEG_CACHE
#      define PN_SEG_CACHE 16 /* 返した切れ端を、スレッドごとにこの数まで取っておく(深い呼び出しを繰り返しても mmap し直さない) */
#    endif
static PN_TLS pn_seg *pn_seg_now;   /* いま頼みを渡す切れ端(入口が最初に読む) */
static PN_TLS pn_seg *pn_seg_spare; /* 取っておいた切れ端 */
static PN_TLS uint32_t pn_seg_nspare;
static pthread_key_t pn_seg_key;    /* スレッドが終わるときに、取っておいた切れ端を返す */
static pthread_once_t pn_seg_key_once = PTHREAD_ONCE_INIT;

static void pn_seg_unmap(pn_seg *s) {
#    ifdef PN_TSAN
  __tsan_destroy_fiber(s->fiber);
#    endif
  munmap(s->base, PN_SEG_SIZE);
  free(s);
}
static void pn_seg_thread_exit(void *p) {
  for (pn_seg *s = p, *n; s != nullptr; s = n) {
    n = s->next_spare;
    pn_seg_unmap(s);
  }
}
static void pn_seg_key_init(void) { pthread_key_create(&pn_seg_key, pn_seg_thread_exit); }

/* 切れ端から、頼んだ側へ戻る(次の頼みが来たら、ここから続く) */
static void pn_seg_yield(pn_seg *s) {
#    ifdef PN_TSAN
  __tsan_switch_to_fiber(s->caller_fiber, 0);
#    endif
#    ifdef PN_ASAN
  __sanitizer_start_switch_fiber(&s->fake, s->caller_bottom, s->caller_size);
#    endif
  swapcontext(&s->ctx, &s->back);
#    ifdef PN_ASAN
  __sanitizer_finish_switch_fiber(s->fake, &s->caller_bottom, &s->caller_size);
#    endif
}

/* 切れ端の上で動く関数。頼みを 1 つずつ行い、エラーならそれを覚えて、頼んだ側へ戻る。終わらない */
static void pn_seg_entry(void) {
  pn_seg *s = pn_seg_now;
#    ifdef PN_ASAN
  __sanitizer_finish_switch_fiber(nullptr, &s->caller_bottom, &s->caller_size);
#    endif
  for (;;) {
    jmp_buf jb;
    jmp_buf *outer = pn_jmp;
    pn_jmp = &jb;
    pn_grow_req *rq = s->rq;
    if (setjmp(jb) == 0) {
      rq->r = rq->kind == 0 ? pn_apply(rq->f, rq->a) : pn_direct(rq->fn, rq->nc, rq->caps, rq->a);
      rq->failed = false;
    } else {
      rq->failed = true;
    }
    pn_jmp = outer;
    pn_seg_yield(s);
  }
}

static pn_seg *pn_seg_new(void) {
  pn_seg *s = malloc(sizeof *s);
  if (s == nullptr) pn_fail("メモリが足りません");
  void *m = mmap(nullptr, PN_SEG_SIZE, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_STACK, -1, 0);
  if (m == MAP_FAILED) {
    free(s);
    pn_fail("メモリが足りません");
  }
  s->base = m;
  mprotect(s->base, 4096, PROT_NONE); /* 番兵: 床の余白を越えて伸びたら、黙って壊さずに落ちる */
  if (getcontext(&s->ctx) != 0) {
    pn_seg_unmap(s);
    pn_fail("スタックを継ぎ足せません");
  }
  s->ctx.uc_stack.ss_sp = s->base;
  s->ctx.uc_stack.ss_size = PN_SEG_SIZE;
  s->ctx.uc_link = nullptr;
  makecontext(&s->ctx, pn_seg_entry, 0);
#    ifdef PN_TSAN
  s->fiber = __tsan_create_fiber(0);
#    endif
#    ifdef PN_ASAN
  s->fake = nullptr;
#    endif
  return s;
}

[[gnu::noinline]] static pn_val pn_grow(pn_grow_req *rq) {
  if (pn_stack_grown + PN_SEG_SIZE > PN_STACK_MAX) pn_fail("スタックがあふれました");
  pn_seg *s = pn_seg_spare;
  if (s != nullptr) {
    pn_seg_spare = s->next_spare;
    pn_seg_nspare--;
    pthread_setspecific(pn_seg_key, pn_seg_spare);
  } else {
    s = pn_seg_new();
  }
  s->rq = rq;

  pn_seg *outer_seg = pn_seg_now;
  uintptr_t outer_floor = pn_stack_floor;
#    ifdef PN_TSAN
  uint32_t outer_depth = pn_tsan_depth;
  pn_tsan_depth = 0;
  s->caller_fiber = __tsan_get_current_fiber();
  __tsan_switch_to_fiber(s->fiber, 0);
#    endif
  pn_seg_now = s;
  pn_stack_grown += PN_SEG_SIZE;
  pn_stack_floor = (uintptr_t)s->base + 4096 + PN_SEG_MARGIN;
#    ifdef PN_ASAN
  __sanitizer_start_switch_fiber(&s->caller_fake, s->base, PN_SEG_SIZE);
#    endif
  swapcontext(&s->back, &s->ctx);
#    ifdef PN_ASAN
  __sanitizer_finish_switch_fiber(s->caller_fake, nullptr, nullptr);
#    endif
  pn_seg_now = outer_seg;
  pn_stack_grown -= PN_SEG_SIZE;
  pn_stack_floor = outer_floor;
#    ifdef PN_TSAN
  pn_tsan_depth = outer_depth;
#    endif
  bool failed = rq->failed;
  pn_val r = rq->r;
  if (pn_seg_nspare < PN_SEG_CACHE) {
    s->next_spare = pn_seg_spare;
    pn_seg_spare = s;
    pn_seg_nspare++;
    pthread_once(&pn_seg_key_once, pn_seg_key_init);
    pthread_setspecific(pn_seg_key, s);
  } else {
    pn_seg_unmap(s); /* 切れ端の上の文脈は、頼みを待っているところで止まっている。そのまま捨ててよい */
  }
  if (failed) longjmp(*pn_jmp, 1); /* 文面は pn_err_msg にある。このスタックの上で、外へ投げ直す */
  return r;
}

/* 継ぎ足しはまれなので、呼び出しの道を太らせないよう、インライン展開させない */
[[gnu::noinline]] PN_API pn_val pn_grow_apply(pn_val f, pn_val a) {
  pn_grow_req rq = {.kind = 0, .f = f, .a = a};
  return pn_grow(&rq);
}
[[gnu::noinline]] PN_API pn_val pn_grow_direct(pn_fn fn, uint32_t nc, pn_val *caps, pn_val a) {
  pn_grow_req rq = {.kind = 1, .fn = fn, .nc = nc, .caps = caps, .a = a};
  return pn_grow(&rq);
}
#  else
/* 継ぎ足せないとき: 床で止める */
PN_API pn_val pn_grow_apply([[maybe_unused]] pn_val f, [[maybe_unused]] pn_val a) { pn_fail("スタックがあふれました"); }
PN_API pn_val pn_grow_direct([[maybe_unused]] pn_fn fn, [[maybe_unused]] uint32_t nc, [[maybe_unused]] pn_val *caps,
                             [[maybe_unused]] pn_val a) {
  pn_fail("スタックがあふれました");
}
#  endif
#endif

/* ---- 算術 ---- */

[[noreturn]] static void pn_arg_error(const char *op) {
#ifdef PN_LIB
  char msg[128];
  snprintf(msg, sizeof msg, "演算の引数が合いません: %s", op);
  pn_fail(msg);
#endif
  fflush(stdout);
  fprintf(stderr, "実行時エラー: 演算の引数が合いません: %s\n", op);
  exit(1);
}

#define PN_ARITH(NAME, OPNAME, BODY)                                  \
  PN_API pn_val NAME(pn_val a, pn_val b) {                            \
    if (a->kind != PN_INT || b->kind != PN_INT) pn_arg_error(OPNAME); \
    int64_t x = a->u.i, y = b->u.i, r = 0;                            \
    BODY                                                              \
    pn_drop(a);                                                       \
    pn_drop(b);                                                       \
    return pn_int(r);                                                 \
  }

PN_ARITH(pn_add, "add", if (ckd_add(&r, x, y)) pn_fail("整数があふれました");)
PN_ARITH(pn_sub, "sub", if (ckd_sub(&r, x, y)) pn_fail("整数があふれました");)
PN_ARITH(pn_mul, "mul", if (ckd_mul(&r, x, y)) pn_fail("整数があふれました");)
/* ユークリッドの割り算: x = y·q + r、0 <= r < |y|。余りはいつも 0 以上(数学の mod と同じ。stage0 と同じ) */
PN_ARITH(pn_div, "div",
         if (y == 0) pn_fail("0 で割りました");
         if (x == INT64_MIN && y == -1) pn_fail("整数があふれました");
         r = (y == -1) ? -x : x / y;
         int64_t m = (y == -1) ? 0 : x % y;
         if (m < 0) r = (y > 0) ? r - 1 : r + 1;)
PN_ARITH(pn_mod, "mod",
         if (y == 0) pn_fail("0 で割りました");
         r = (y == -1) ? 0 : x % y;
         if (r < 0) r = (y > 0) ? r + y : r - y;)

PN_API int pn_str_cmp(pn_val a, pn_val b) {
  uint32_t m = a->n < b->n ? a->n : b->n;
  int c = memcmp(pn_str_data(a), pn_str_data(b), m);
  if (c != 0) return c < 0 ? -1 : 1;
  return a->n == b->n ? 0 : (a->n < b->n ? -1 : 1);
}

/* 構造の等しさ(借用)。関数を含まないデータなら、どの型でも比べられる。
   型が違えば(別の和の構成子、Int と Str など)等しくない。関数に当たったら止まる。
   左から順に調べ、最後の要素はループで調べる(長いリストでも C のスタックが深くならない)。stage0 の Core.equal と同じ順 */
PN_API bool pn_equal(pn_val a, pn_val b) {
  for (;;) {
    if (a->kind == PN_FUN || b->kind == PN_FUN) pn_fail("関数は比べられません");
    if (a->kind != b->kind) return false;
    switch (a->kind) {
      case PN_INT: return a->u.i == b->u.i;
      case PN_CHAR: return a->u.i == b->u.i;
      case PN_STR: return pn_str_cmp(a, b) == 0;
      case PN_TUPLE:
        if (a->n != b->n) return false;
        if (a->n == 0) return true;
        for (uint32_t i = 0; i + 1 < a->n; i++)
          if (!pn_equal(a->f[i], b->f[i])) return false;
        a = a->f[a->n - 1];
        b = b->f[b->n - 1];
        continue;
      case PN_INJECT:
        if (a->sum != b->sum || a->tag != b->tag) return false;
        a = a->f[0];
        b = b->f[0];
        continue;
      case PN_LIST:
        if (a->n != b->n) return false;
        if (a->n == 0) return true;
        for (uint32_t i = 0; i + 1 < a->n; i++)
          if (!pn_equal(pn_list_at(a, i), pn_list_at(b, i))) return false;
        a = pn_list_at(a, a->n - 1);
        b = pn_list_at(b, b->n - 1);
        continue;
      case PN_FUN:
      case PN_BUF: break;
    }
    pn_fail("比べられない値です");
  }
}

/* a と b の所有権を受け取り、比較の結果を bool で返す */
PN_API bool pn_eq_b(pn_val a, pn_val b) {
  bool r = pn_equal(a, b);
  pn_drop(a);
  pn_drop(b);
  return r;
}

PN_API bool pn_lt_b(pn_val a, pn_val b) {
  bool r;
  if (a->kind == PN_INT && b->kind == PN_INT) r = a->u.i < b->u.i;
  else if (a->kind == PN_STR && b->kind == PN_STR) r = pn_str_cmp(a, b) < 0;
  else pn_arg_error("lt");
  pn_drop(a);
  pn_drop(b);
  return r;
}


/* ---- 文字列をつなぐ ---- */

/* <s1, s2, …> -> concat。リストの所有権を受け取る。確保は 1 回(長さを先に数える) */
PN_API pn_val pn_concat(pn_val xs) {
  if (xs->kind != PN_LIST) pn_fail("concat は Str のリストを受けます");
  size_t len = 0;
  for (uint32_t i = 0; i < xs->n; i++) {
    pn_val s = pn_list_at(xs, i);
    if (s->kind != PN_STR) pn_fail("concat はリストの中の Str だけをつなぎます");
    len += s->n;
  }
  if (len > UINT32_MAX) pn_fail("文字列が長すぎます");
  pn_val o = pn_alloc(PN_STR, len + 1);
  o->n = (uint32_t)len;
  char *p = (char *)o->f;
  for (uint32_t i = 0; i < xs->n; i++) {
    pn_val s = pn_list_at(xs, i);
    memcpy(p, pn_str_data(s), s->n);
    p += s->n;
  }
  *p = '\0';
  pn_drop(xs);
  return o;
}

/* ---- 文字列を読む(Str の決まり、正しい UTF-8 を壊しうるものだけ。2026-12-11) ---- */

/* Char の番号。所有権を受け取る */
PN_API pn_val pn_codePoint(pn_val c) {
  if (c->kind != PN_CHAR) pn_arg_error("codePoint");
  int64_t i = c->u.i;
  pn_drop(c);
  return pn_int(i);
}

/* Char を 1 字の Str にする。所有権を受け取る */
PN_API pn_val pn_toStr(pn_val c) {
  if (c->kind != PN_CHAR) pn_arg_error("toStr");
  int64_t v = c->u.i;
  pn_drop(c);
  char b[4];
  uint32_t k;
  if (v < 0x80) b[0] = (char)v, k = 1;
  else if (v < 0x800) b[0] = (char)(0xC0 | (v >> 6)), b[1] = (char)(0x80 | (v & 0x3F)), k = 2;
  else if (v < 0x10000)
    b[0] = (char)(0xE0 | (v >> 12)), b[1] = (char)(0x80 | ((v >> 6) & 0x3F)), b[2] = (char)(0x80 | (v & 0x3F)), k = 3;
  else
    b[0] = (char)(0xF0 | (v >> 18)), b[1] = (char)(0x80 | ((v >> 12) & 0x3F)),
    b[2] = (char)(0x80 | ((v >> 6) & 0x3F)), b[3] = (char)(0x80 | (v & 0x3F)), k = 4;
  pn_val s = pn_alloc(PN_STR, k + 1);
  s->n = k;
  memcpy((char *)s->f, b, k);
  ((char *)s->f)[k] = '\0';
  return s;
}

/* 番号の Char。サロゲートと範囲の外は nullptr。所有権を受け取る */
PN_API pn_val pn_from_code_point(pn_val n) {
  if (n->kind != PN_INT) pn_arg_error("fromCodePoint");
  int64_t v = n->u.i;
  pn_drop(n);
  if (v < 0 || v > 0x10FFFF || (v >= 0xD800 && v <= 0xDFFF)) return nullptr;
  return pn_char(v);
}

/* Str の UTF-8 のバイト数。所有権を受け取る */
PN_API pn_val pn_lenBytes(pn_val s) {
  if (s->kind != PN_STR) pn_arg_error("lenBytes");
  int64_t n = s->n;
  pn_drop(s);
  return pn_int(n);
}

/* 空でない Str か(借用) */
PN_API bool pn_str_nonempty(pn_val v) {
  if (v->kind != PN_STR) pn_arg_error("unconsScalar");
  return v->n > 0;
}

/* 空でない Str(所有)から、束 (先頭の Char | 残りの Str)。Str はいつも正しい UTF-8 */
PN_API pn_val pn_uncons_scalar(pn_val s) {
  const unsigned char *p = (const unsigned char *)pn_str_data(s);
  uint32_t k = p[0] < 0x80 ? 1 : p[0] < 0xE0 ? 2 : p[0] < 0xF0 ? 3 : 4;
  int64_t c = k == 1 ? p[0] : (p[0] & (0x7F >> k));
  for (uint32_t i = 1; i < k; i++) c = (c << 6) | (p[i] & 0x3F);
  uint32_t m = s->n - k;
  pn_val rest = pn_alloc(PN_STR, m + 1);
  rest->n = m;
  memcpy((char *)rest->f, (const char *)p + k, m);
  ((char *)rest->f)[m] = '\0';
  pn_drop(s);
  pn_val xs[2] = { pn_char(c), rest };
  return pn_tuple(2, xs);
}

/* Str の [start, end) のバイトを切り出す。両端が字の切れ目にないとき、範囲の外のときは nullptr。
   s と span(束 (Int | Int))の所有権を受け取る */
PN_API pn_val pn_slice_span(pn_val s, pn_val span) {
  if (s->kind != PN_STR || span->kind != PN_TUPLE || span->n != 2
      || span->f[0]->kind != PN_INT || span->f[1]->kind != PN_INT) pn_arg_error("sliceSpan");
  int64_t a = span->f[0]->u.i, b = span->f[1]->u.i, n = s->n;
  const unsigned char *p = (const unsigned char *)pn_str_data(s);
  pn_val r = nullptr;
  if (0 <= a && a <= b && b <= n && (a == n || (p[a] & 0xC0) != 0x80) && (b == n || (p[b] & 0xC0) != 0x80)) {
    uint32_t m = (uint32_t)(b - a);
    r = pn_alloc(PN_STR, m + 1);
    r->n = m;
    memcpy((char *)r->f, (const char *)p + a, m);
    ((char *)r->f)[m] = '\0';
  }
  pn_drop(s);
  pn_drop(span);
  return r;
}

/* ---- 表示(stage0 の Core.show と同じ書式) ---- */

/* 文字 'a'(stage0 の Core.quote_char と同じ) */
PN_API void pn_show_char(FILE *o, int64_t c) {
  if (c == '\'') fputs("'\\''", o);
  else if (c == '\\') fputs("'\\\\'", o);
  else if (c == '\n') fputs("'\\n'", o);
  else if (c == '\t') fputs("'\\t'", o);
  else if (c < 0x20 || c == 0x7F) fprintf(o, "'\\u{%X}'", (unsigned)c);
  else {
    char b[4];
    int k;
    if (c < 0x80) b[0] = (char)c, k = 1;
    else if (c < 0x800) b[0] = (char)(0xC0 | (c >> 6)), b[1] = (char)(0x80 | (c & 0x3F)), k = 2;
    else if (c < 0x10000)
      b[0] = (char)(0xE0 | (c >> 12)), b[1] = (char)(0x80 | ((c >> 6) & 0x3F)), b[2] = (char)(0x80 | (c & 0x3F)), k = 3;
    else
      b[0] = (char)(0xF0 | (c >> 18)), b[1] = (char)(0x80 | ((c >> 12) & 0x3F)),
      b[2] = (char)(0x80 | ((c >> 6) & 0x3F)), b[3] = (char)(0x80 | (c & 0x3F)), k = 4;
    fputc('\'', o);
    fwrite(b, 1, (size_t)k, o);
    fputc('\'', o);
  }
}

PN_API void pn_show_str(FILE *o, pn_val v) {
  fputc('"', o);
  const char *s = pn_str_data(v);
  for (uint32_t i = 0; i < v->n; i++) {
    switch (s[i]) {
      case '"': fputs("\\\"", o); break;
      case '\\': fputs("\\\\", o); break;
      case '\n': fputs("\\n", o); break;
      case '\r': fputs("\\r", o); break;
      case '\t': fputs("\\t", o); break;
      default: fputc(s[i], o);
    }
  }
  fputc('"', o);
}

PN_API void pn_show(FILE *o, pn_val v) {
  switch (v->kind) {
    case PN_INT: fprintf(o, "%" PRId64, v->u.i); break;
    case PN_CHAR: pn_show_char(o, v->u.i); break;
    case PN_STR: pn_show_str(o, v); break;
    case PN_FUN: fputs("<関数>", o); break;
    case PN_TUPLE:
      fputc('(', o);
      for (uint32_t i = 0; i < v->n; i++) {
        if (i > 0) fputs(" | ", o);
        pn_show(o, v->f[i]);
      }
      fputc(')', o);
      break;
    case PN_LIST:
      fputc('<', o);
      for (uint32_t i = 0; i < v->n; i++) {
        if (i > 0) fputs(", ", o);
        pn_show(o, pn_list_at(v, i));
      }
      fputc('>', o);
      break;
    case PN_INJECT: {
      /* 構成子の名前は、生成するコードが pn_sum_names に入れる。なければ「タグ3」のように番号 */
      const char *nm = pn_sum_names[v->sum] ? pn_sum_names[v->sum][v->tag] : nullptr;
      if (nm) fprintf(o, "%s ", nm);
      else fprintf(o, "タグ%u ", (unsigned)v->tag);
      pn_show(o, v->f[0]);
      break;
    }
    case PN_BUF: break;
  }
}

/* ---- 起動と終了 ---- */

#if defined(PN_HAVE_SIGALTSTACK) && !defined(PN_LIB)
PN_API void pn_on_segv([[maybe_unused]] int sig) {
  static const char msg[] = "実行時エラー: スタックがあふれました\n";
  [[maybe_unused]] ssize_t w = write(2, msg, sizeof msg - 1);
  _exit(1);
}
#endif

PN_API void pn_init(void) {
#if defined(PN_HAVE_SIGALTSTACK) && !defined(PN_LIB)
  /* 末尾でない再帰に備えて、スタックの上限を 256MiB まで上げる(足りなければ下のハンドラが報告する) */
  struct rlimit rl;
  if (getrlimit(RLIMIT_STACK, &rl) == 0) {
    rlim_t want = (rlim_t)256 * 1024 * 1024;
    if (rl.rlim_max != RLIM_INFINITY && rl.rlim_max < want) want = rl.rlim_max;
    if (rl.rlim_cur != RLIM_INFINITY && rl.rlim_cur < want) {
      rl.rlim_cur = want;
      setrlimit(RLIMIT_STACK, &rl);
    }
  }
  static char altstack[64 * 1024];
  stack_t ss = {.ss_sp = altstack, .ss_size = sizeof altstack, .ss_flags = 0};
  sigaltstack(&ss, nullptr);
  struct sigaction sa = {.sa_handler = pn_on_segv, .sa_flags = SA_ONSTACK};
  sigemptyset(&sa.sa_mask);
  sigaction(SIGSEGV, &sa, nullptr);
#endif
  for (int64_t i = PN_SMALL_LO; i <= PN_SMALL_HI; i++) {
    pn_val o = pn_alloc(PN_INT, 0);
    o->u.i = i;
    pn_small_ints[i - PN_SMALL_LO] = pn_immortal(o);
  }
  pn_unit = pn_immortal(pn_tuple(0, nullptr));
  pn_tag1_unit = pn_immortal(pn_inject(PN_SUM_1, PN_TAG_1, pn_unit));
  pn_tag2_unit = pn_immortal(pn_inject(PN_SUM_1, PN_TAG_2, pn_unit));
  pn_nil = pn_immortal(pn_view(nullptr, 0, 0));
}

/* PN_STATS=1 で確保・解放・live を表示する(そのとき live が 0 でなければ終了コード 2) */
PN_API int pn_finish(void) {
  int64_t live = (int64_t)pn_allocs - (int64_t)pn_frees;
  if (getenv("PN_STATS") != nullptr)
    fprintf(stderr, "allocs=%" PRIu64 " frees=%" PRIu64 " live=%" PRId64 "\n",
            pn_allocs, pn_frees, live);
  return (getenv("PN_STATS") != nullptr && live != 0) ? 2 : 0;
}

#ifdef PN_LIB
/* ---- ライブラリの入口と出口(生成した公開関数が使う) ----
   公開関数の形:
     if (!pn_lib_enter(err, cap)) return 1;
     jmp_buf jb; pn_jmp = &jb;
     if (setjmp(jb) != 0) { pn_lib_error(err, cap); return 1; }
     … 呼び出して、結果を C の値にする …
     pn_lib_leave(); return 0; */

static void sara_lib_setup(void); /* 生成したコードが書く: 構成子の名前の表、定数、大域の定義 */

static pthread_once_t pn_lib_once = PTHREAD_ONCE_INIT;
static bool pn_lib_init_failed;
static char pn_lib_init_msg[512];
static PN_TLS bool pn_lib_busy;
static atomic_uint_fast64_t pn_lib_leaks; /* 呼び出しの終わりに残っていた値の数(参照カウントの漏れ。試験で 0 を確かめる) */

/* このスレッドのスタックの床を決める。あふれる前に止めるので、端から少し余白を残す */
PN_API void pn_lib_stack_floor(void) {
  if (pn_stack_floor != 0) return;
  uintptr_t lo = 0, size = 0;
#if defined(__linux__) || defined(__GLIBC__)
  pthread_attr_t attr;
  if (pthread_getattr_np(pthread_self(), &attr) == 0) {
    void *addr;
    size_t sz;
    if (pthread_attr_getstack(&attr, &addr, &sz) == 0) lo = (uintptr_t)addr, size = sz;
    pthread_attr_destroy(&attr);
  }
#elif defined(__APPLE__)
  size = pthread_get_stacksize_np(pthread_self());
  lo = (uintptr_t)pthread_get_stackaddr_np(pthread_self()) - size;
#endif
  uintptr_t here = (uintptr_t)__builtin_frame_address(0);
  if (size == 0 || here < lo || here > lo + size) {
    /* 分からなければ、いまの所から 512KiB まで使う */
    lo = here > 512 * 1024 ? here - 512 * 1024 : 1;
    size = 0;
  }
  uintptr_t margin = size / 4;
  if (margin > 256 * 1024) margin = 256 * 1024;
  if (margin < 64 * 1024) margin = 64 * 1024;
  pn_stack_floor = lo + margin;
}

static void pn_lib_init_once(void) {
  jmp_buf jb;
  pn_jmp = &jb;
  pn_lib_stack_floor();
  if (setjmp(jb) == 0) {
    sara_lib_setup();
    /* 作った値(定数と大域の定義と、その中身)は全部、不滅にする。どのスレッドからも読むだけになる */
    for (pn_link *h = pn_live; h != nullptr; h = h->next) ((pn_val)(void *)(h + 1))->rc = PN_IMMORTAL;
  } else {
    pn_lib_init_failed = true;
    pn_copy_msg(pn_lib_init_msg, sizeof pn_lib_init_msg, pn_err_msg);
  }
  pn_live = nullptr; /* 不滅にした値は、もうつながない(失敗したときの値は、そのまま残す) */
  pn_jmp = nullptr;
  pn_allocs = pn_frees = 0;
}

/* 呼び出しを始める。始められないとき(大域の定義の計算に失敗した、同じスレッドで入れ子に呼んだ)は false */
PN_API bool pn_lib_enter(char *err, size_t cap) {
  pthread_once(&pn_lib_once, pn_lib_init_once);
  if (pn_lib_init_failed) {
    pn_copy_msg(err, cap, pn_lib_init_msg);
    return false;
  }
  if (pn_lib_busy) {
    pn_copy_msg(err, cap, "呼び出しの中から、もう一度呼ぶことはできません");
    return false;
  }
  pn_lib_stack_floor();
  pn_depth_reset(); /* エラーで戻った呼び出しの数え残し */
  pn_lib_busy = true;
  return true;
}

/* この呼び出しで確保して、まだ生きている値を、中身をたどらずに全部解放する */
PN_API uint64_t pn_lib_free_live(void) {
  uint64_t n = 0;
  pn_link *h = pn_live;
  while (h != nullptr) {
    pn_link *next = h->next;
    free(h);
    h = next;
    n++;
  }
  pn_live = nullptr;
  return n;
}

/* エラーで入口に戻ったとき */
PN_API void pn_lib_error(char *err, size_t cap) {
  pn_lib_free_live();
  pn_copy_msg(err, cap, pn_err_msg);
  pn_jmp = nullptr;
  pn_lib_busy = false;
}

/* 正しく終わったとき。残っている値があれば、参照カウントの漏れとして数えてから解放する */
PN_API void pn_lib_leave(void) {
  uint64_t n = pn_lib_free_live();
  if (n != 0) atomic_fetch_add(&pn_lib_leaks, n);
  pn_jmp = nullptr;
  pn_lib_busy = false;
}

/* 結果の Int を取り出す(所有権を受け取る) */
PN_API int64_t pn_lib_int(pn_val v) {
  if (v->kind != PN_INT) pn_fail("結果が Int ではありません");
  int64_t i = v->u.i;
  pn_drop(v);
  return i;
}
#endif

#endif /* PN_RT_H */
