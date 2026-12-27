/* pn_rt.h -- sara2c のランタイム (ISO C23)
 *
 * 値はヒープ上の pn_obj で、参照カウントで解放する。ただし Int と Char は箱に入れない(下の「即値」)。
 *   - 変数を使うときは pn_dup、使い終わったら pn_drop。
 *   - 関数に渡した引数と、関数が返す値は「所有」している(受け取った側が drop する)。
 *   - 末尾呼び出しはトランポリンで行うので、末尾再帰はスタックを積まない。
 *   - 定数と unit / 1 番目の構成子 () / 2 番目の構成子 () は不滅(rc = PN_IMMORTAL)で、dup / drop は何もしない。
 *   - Int と Char は、ポインタの下位 2 ビットに印を付けた即値(確保しない。dup / drop は何もしない)。
 *     ポインタに入らない大きさの Int だけ、PN_INT の箱に入れる。値の種類は pn_kind_of で見る(v->kind は箱のときだけ)。
 * 値の約束は stage0 のインタプリタ(core.ml)と同じ:
 *   和のタグは構成子の位置(1 始まり)。0 はどのタグでもない。
 *   比較の結果などは、1 番目(成り立つ。Up)か 2 番目(成り立たない。Down)。
 *   リストは和ではなく、配列の一部を指す見方(PN_LIST)。(:)? で聞いたときだけ Up (先頭 | 残り) か Down () になる。
 *
 * 生成したプログラムを読むための言葉(これだけ知っていれば、ランタイムの中身は見なくてよい):
 *   Int、Str、List、色 …      どれも pn_val の別名。C は区別しない。読み手のための札
 *   pn_int(3)、pn_char(U'あ')   数と文字。文字列は str_赤 のような名前
 *   pn_tuple(a, b)、pn_list(a, b, c)、pn_new(色, Red)、pn_new(二択, Up, x)
 *                               束、リスト、構成子。中身は渡した値の持ち主になる(数は自分で数える)
 *   pn_dup(x)                   x をもう 1 回使う(持ち主を 1 人ふやす)
 *   pn_drop(x)                  x をもう使わない(持ち主を 1 人へらす。0 人になったら片づける)
 *   pn_eq(a, b)、pn_lt(a, b)    比べるだけ。pn_eq_drop と pn_lt_drop は、比べてから 2 つとも手放す
 *   pn_is(x, 色, Red)           x は 色.Red か(見るだけ)
 *   pn_tag_of(x, 色)            x の札(switch で 色_Red などと比べる)。pn_tag_take は、見てから x を手放す
 *   pn_unwrap(x)                構成子の中身を取り出す(x は手放す)
 *   pn_open(t, &a, &b)          束を開いて、成分を a と b に入れる(t は手放す)。リストの先頭と残りは pn_uncons(xs, &h, &t)
 *   f(a, b)                     sara の定義は、そのまま C の関数。引数は渡した先が片づける
 *   pn_value(f)、pn_closure(f_fn, x)   関数を値にする。後ろに並べた x は、関数が持っていく値
 *   pn_apply(f, x)              値になった関数を呼ぶ
 *   return pn_tail(f, x);  return pn_tailcall(g, x);
 *                               末尾呼び出し。自分は先に終わり、呼び出しは戻った先が行う(スタックを積まない)
 *   pn_run(f(x))                末尾呼び出しで終わるかもしれない関数(pn_bounce を返すもの)を、答えが出るまで進める
 */
#ifndef PN_RT_H
#define PN_RT_H

/* PN_LIB: ライブラリとして出力したとき(sara2c --lib)。生成した .c が、この見出しの前で定義する。
   main を持たず、公開した関数を外(Haskell など)から呼ぶ。そのため:
   - 実行時エラーで exit しない。呼び出しの入口に戻り(longjmp)、その呼び出しで確保した値を全部解放して、エラーを返す。
   - 呼び出しの状態(末尾呼び出しの受け渡し、数え上げ)は thread_local。どのスレッドからでも同時に呼べる。
   - 大域の定義の値は、最初の呼び出しで 1 回だけ作り(pthread_once)、そのあとは不滅にして、読むだけにする。
   - スタックは、足りなくなったらヒープから継ぎ足し(下の「スタックの継ぎ足し」)、上限に届いたらエラーにする(シグナルは使わない)。 */
/* PN_PAR: 並列束のレーンを、ほかのスレッドでも動かせるようにしたとき(sara2c --par)。下の「並列」。
   プログラム(main があるもの)だけで使う。PN_LIB とは一緒に使わない。 */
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

#if defined(PN_LIB) && defined(PN_PAR)
#  error "PN_LIB と PN_PAR は一緒に使えません"
#endif
#if defined(PN_PAR) && (defined(__GNUC__) || defined(__clang__))
#  include <pthread.h>
#  include <setjmp.h>
#  include <stdatomic.h>
/* プログラム(共有ライブラリにはならない)なので、いちばん速い形で読む。gcc は PIE で、何も言わないと
   スレッドごとの値を読むたびに GOT を 1 回余分に引く(fib で 1 割遅くなった) */
#  define PN_TLS thread_local __attribute__((tls_model("local-exec")))
#elif defined(PN_LIB) || defined(PN_PAR)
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
/* 値を 1 つ扱うたびに通る小さな関数(dup / drop、種類を見る、即値)。呼び出しにせず、必ずその場に展開する。
   展開しないと、即値の分かれ道が増えたぶんだけ gcc が展開をやめ、遅くなる */
#if defined(__GNUC__) || defined(__clang__)
#  define PN_HOT [[maybe_unused]] static inline __attribute__((always_inline))
#else
#  define PN_HOT [[maybe_unused]] static inline
#endif

typedef struct pn_obj pn_obj;
typedef pn_obj *pn_val;
/* clo は呼ばれた関数自身(借用)、arg は引数(所有) */
typedef pn_val (*pn_fn)(pn_obj *clo, pn_val arg);
/* 末尾呼び出しで終わるかもしれない関数の結果。pn_run に渡すと答えになる */
typedef pn_val pn_bounce;

/* 止まらない再帰も、使わない定義も、sara では正しいプログラム */
#if defined(__GNUC__) || defined(__clang__)
#  pragma GCC diagnostic ignored "-Wunused-function"
#  if defined(__clang__) || __GNUC__ >= 12
#    pragma GCC diagnostic ignored "-Winfinite-recursion"
#  endif
/* pn_new(色, Red) のように、... に何も渡さない呼び方。C23 では正しいが、clang 18 は -std=c2x -pedantic でまだ警告する */
#  ifdef __clang__
#    pragma clang diagnostic ignored "-Wgnu-zero-variadic-macro-arguments"
#  endif
#endif

/* 並べた引数の数(0 〜 16)。pn_tuple(a, b) のように、数を書かずに済ませるため。
   それより多いときは、数を書く形(pn_tuple_n など)を使う */
#define PN_COUNT_(_1, _2, _3, _4, _5, _6, _7, _8, _9, _10, _11, _12, _13, _14, _15, _16, n, ...) n
#define PN_COUNT(...) \
  PN_COUNT_(__VA_ARGS__ __VA_OPT__(,) 16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0, 0)
/* 並べた値を配列にする。PN_CAPS は 0 個でもよい(1 つ余分に取る) */
#define PN_ARGS(...) (pn_val[]){ __VA_ARGS__ }
#define PN_CAPS(...) (pn_val[PN_COUNT(__VA_ARGS__) + 1]){ __VA_ARGS__ }

/* 和の番号(1 始まり)とタグから構成子の名前。生成するコードが表を作り、pn_init に渡す。0 は和のない値 */
static const char *const *const *pn_sum_names;
#define PN_NAMES(...) (const char *const[]){ nullptr, __VA_ARGS__ }
enum : uint8_t { PN_SUM_1 = 1 };  /* 最初の和(標準の二択)。比較の結果と (:)? の答えはこの和 */

/* 和の構成子のタグは、位置(1 始まり)。値は core.ml の tag1 / tag2 と同じ。名前(Up など)は、生成するコードが付ける */
enum : uint8_t { PN_TAG_INVALID = 0, PN_TAG_1 = 1, PN_TAG_2 = 2 };

/* () は 0 個の組(PN_TUPLE で n = 0)。「ない」専用の種類は持たない */
/* リストは、共有できる配列 PN_BUF の一部を指す見方 PN_LIST(下の「リスト」) */
/* PN_TASK は並列束のレーン(PN_PAR のときだけ作る。値としては見えない) */
enum pn_kind : uint8_t { PN_INT, PN_STR, PN_TUPLE, PN_INJECT, PN_FUN, PN_LIST, PN_BUF, PN_CHAR, PN_TASK };

struct pn_obj {
  uint32_t rc;
  enum pn_kind kind;
  uint8_t tag;   /* PN_INJECT: タグ(その和の中の位置) */
  uint8_t sum;   /* PN_INJECT: 和の番号。構成子の正体は(和の番号, タグ)。分岐でも確かめる */
  uint8_t cls;   /* 確保の大きさの組(下の「置き場」)。PN_POOL_NONE なら malloc / free だけ */
  uint32_t n;    /* PN_TUPLE / PN_INJECT / PN_FUN: f の個数。PN_STR: バイト数。PN_LIST: 長さ。PN_BUF: 容量 */
  union {
    int64_t i;   /* PN_INT。PN_CHAR: Unicode のスカラ値。PN_LIST: 配列の中の始まり。PN_BUF: 持っている要素の始まり(lo) */
    pn_fn fn;    /* PN_FUN */
    pn_obj *next; /* 置き場で、次の空き */
  } u;
  pn_val f[];    /* PN_STR では UTF-8 のバイト列(NUL 終端)として使う */
};

static_assert(sizeof(void *) >= 4, "pointer size");

/* ---- 即値 ----
   確保した値のアドレスは 4 の倍数なので、下位 2 ビットが空いている。そこに印を付けて、値をポインタに直接入れる。
     ...01: Int。上位のビットが値(ポインタの幅 - 2 ビットの符号つき。64 ビットなら 62 ビット)
     ...11: Char。上位のビットが Unicode のスカラ値
   これに入らない Int(64 ビットなら ±2^61 の外)は、これまでどおり PN_INT の箱に入れる。
   同じ数がいつも同じ形になる(入るなら必ず即値)ので、比べるときに形を気にしなくてよい。 */
enum : uintptr_t { PN_IMM_MASK = 3, PN_IMM_INT = 1, PN_IMM_CHAR = 3 };
#define PN_IMM_MAX (INTPTR_MAX >> 2)
#define PN_IMM_MIN (-PN_IMM_MAX - 1)

PN_HOT bool pn_is_imm(pn_val v) { return ((uintptr_t)v & 1u) != 0; }

PN_HOT pn_val pn_imm(int64_t i, uintptr_t mark) {
  return (pn_val)(((uintptr_t)(intptr_t)i << 2) | mark);
}

/* 値の種類(借用)。即値でも箱でも同じ答え */
PN_HOT enum pn_kind pn_kind_of(pn_val v) {
  uintptr_t b = (uintptr_t)v & PN_IMM_MASK;
  if (b == PN_IMM_INT) return PN_INT;
  if (b == PN_IMM_CHAR) return PN_CHAR;
  return v->kind;
}

/* Int と Char の中身(借用)。符号つきの右シフトは、gcc と clang では算術シフト */
PN_HOT int64_t pn_ival(pn_val v) {
  if (pn_is_imm(v)) return (int64_t)((intptr_t)(uintptr_t)v >> 2);
  return v->u.i;
}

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

#ifdef PN_PAR
/* レーンを動かしているとき、その入口(pn_par_run)。エラーはそこへ戻って、レーンの答えとして持つ */
static PN_TLS sigjmp_buf *pn_task_jb;
static PN_TLS char pn_task_msg[512];
#endif

[[noreturn]] static void pn_fail(const char *msg) {
#ifdef PN_LIB
  pn_copy_msg(pn_err_msg, sizeof pn_err_msg, msg);
  longjmp(*pn_jmp, 1);
#else
#  ifdef PN_PAR
  if (pn_task_jb != nullptr) {
    size_t n = strlen(msg);
    if (n >= sizeof pn_task_msg) n = sizeof pn_task_msg - 1;
    memcpy(pn_task_msg, msg, n);
    pn_task_msg[n] = '\0';
    siglongjmp(*pn_task_jb, 1);
  }
#  endif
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
#endif

/* ---- 置き場 ----
   小さい値(ヘッダーのあとが 8 バイト × PN_POOL_SLOTS まで)は、大きさの組ごとに、解放したものを取っておいて使い回す。
   組の番号は、ヘッダーのあとのバイト数を 8 で切り上げたもの(和の構成子は 1、2 つの組は 2)。
   malloc / free を呼ぶ回数が減る。取っておくのは組ごとに PN_POOL_KEEP 個までで、それより多いと free する。
   置き場はスレッドごと(PN_TLS)。
   ライブラリ(PN_LIB)では使わない: エラーのとき、その呼び出しで確保した値を見出しの列でたどって全部解放するため。
   PN_STATS の allocs / frees は、使い回しても 1 回ずつ数える(値を作った回数と捨てた回数)。 */
enum : uint8_t { PN_POOL_SLOTS = 4, PN_POOL_NONE = UINT8_MAX };
enum : uint32_t { PN_POOL_KEEP = 1u << 16 };
#ifndef PN_LIB
static PN_TLS pn_obj *pn_pool[PN_POOL_SLOTS + 1];
static PN_TLS uint32_t pn_pool_len[PN_POOL_SLOTS + 1];
#endif

PN_API pn_val pn_alloc(enum pn_kind kind, size_t extra) {
  pn_val o;
#ifdef PN_LIB
  o = pn_raw_alloc(sizeof(pn_obj) + extra);
  if (o == nullptr) pn_fail("メモリが足りません");
  o->cls = PN_POOL_NONE;
#else
  size_t words = (extra + sizeof(pn_val) - 1) / sizeof(pn_val);
  if (words <= PN_POOL_SLOTS) {
    uint8_t cls = (uint8_t)words;
    o = pn_pool[cls];
    if (o != nullptr) {
      pn_pool[cls] = o->u.next;
      pn_pool_len[cls]--;
    } else {
      o = malloc(sizeof(pn_obj) + words * sizeof(pn_val));
      if (o == nullptr) pn_fail("メモリが足りません");
    }
    o->cls = cls;
  } else {
    o = malloc(sizeof(pn_obj) + extra);
    if (o == nullptr) pn_fail("メモリが足りません");
    o->cls = PN_POOL_NONE;
  }
#endif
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
  if (pn_is_imm(v)) return v;
  v->rc = PN_IMMORTAL;
  pn_allocs--; /* 解放されないので live には数えない */
  return v;
}

#ifdef PN_PAR
/* ほかのスレッドからも見える値(共有の印)。rc の最上位のビットで表し、その値の参照カウントだけ不可分の操作で数える。
   印のない値は、作ったスレッドだけが触るので、今までどおりふつうに数える。PN_IMMORTAL(全部のビットが 1)も印を含むが、数えない */
enum : uint32_t { PN_MT = UINT32_C(0x80000000) };
/* 印のある値と不滅の値の数え方。呼び出しにして、ふつうの値の道(よく通る)を印のないときと同じ大きさに保つ
   (大きくなると、gcc が呼び出しを展開しなくなり、末尾でない再帰の 1 段あたりのスタックが増える) */
[[gnu::noinline]] static void pn_inc_mt(pn_val v) { __atomic_fetch_add(&v->rc, 1, __ATOMIC_RELAXED); }
[[gnu::noinline]] static bool pn_dec_mt(pn_val v) {
  return v->rc != PN_IMMORTAL && __atomic_sub_fetch(&v->rc, 1, __ATOMIC_ACQ_REL) == PN_MT;
}
/* 不滅の値(大域の関数など)はよく通るので、先に見て、その場で返す(遠くへ跳ばない) */
PN_HOT pn_val pn_dup(pn_val v) {
  if (pn_is_imm(v)) return v;
  uint32_t r = v->rc;
  if (r == PN_IMMORTAL) return v;
  if (r < PN_MT) v->rc = r + 1;
  else pn_inc_mt(v);
  return v;
}
/* 箱の値の数を 1 つ減らし、0 になったら true(不滅の値なら何もしない) */
PN_HOT bool pn_dec(pn_val v) {
  uint32_t r = v->rc;
  if (r < PN_MT) {
    v->rc = r - 1;
    return r == 1;
  }
  return pn_dec_mt(v);
}
#else
PN_HOT pn_val pn_dup(pn_val v) {
  if (!pn_is_imm(v) && v->rc != PN_IMMORTAL) v->rc++;
  return v;
}
PN_HOT bool pn_dec(pn_val v) { return --v->rc == 0; }
#endif

#ifdef PN_PAR
/* レーン(PN_TASK)の中身。値の f[] の場所に置く */
enum : int { PN_T_LATENT, PN_T_QUEUED, PN_T_RUNNING, PN_T_DONE, PN_T_FAILED };
typedef struct pn_task_rec {
  int state;          /* PN_T_*。QUEUED から先へは、待ち行列の錠を持って変える。DONE と FAILED は不可分に書く */
  pn_val clo;         /* レーンの関数(所有)。動かし始めたら nullptr */
  pn_val result;      /* 答え(所有) */
  char *err;          /* 失敗したときの文面(malloc) */
  pn_obj *qnext;      /* 待ち行列 */
} pn_task_rec;
PN_API inline pn_task_rec *pn_task_of(pn_val t) { return (pn_task_rec *)(void *)t->f; }
#endif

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
#ifdef PN_PAR
    else if (o->kind == PN_TASK) {
      /* 答えや関数が残っていれば(エラーのあとなど)、それも捨てる。f[] は使わないので、ここで直接 */
      pn_task_rec *t = pn_task_of(o);
      pn_val kids[2] = { t->clo, t->result };
      for (int k = 0; k < 2; k++) {
        pn_val c = kids[k];
        if (c == nullptr || pn_is_imm(c) || c->rc == PN_IMMORTAL || !pn_dec(c)) continue;
        if (top == cap) {
          cap *= 2;
          pn_val *ns = stack == small ? malloc(cap * sizeof *stack) : realloc(stack, cap * sizeof *stack);
          if (ns == nullptr) pn_fail("メモリが足りません");
          if (stack == small) memcpy(ns, small, top * sizeof *stack);
          stack = ns;
        }
        stack[top++] = c;
      }
      free(t->err);
    }
#endif
    else if (o->kind == PN_LIST) to = o->f[0] != nullptr ? 1 : 0;
    else if (o->kind == PN_BUF) from = (uint32_t)o->u.i, to = o->n;
    {
      for (uint32_t i = from; i < to; i++) {
        pn_val c = o->f[i];
        if (pn_is_imm(c)) continue;
#ifndef PN_PAR
        if (c->rc == PN_IMMORTAL) continue;
#endif
        if (pn_dec(c)) {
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
#ifdef PN_LIB
    pn_raw_free(o);
#else
    uint8_t cls = o->cls;
    if (cls != PN_POOL_NONE && pn_pool_len[cls] < PN_POOL_KEEP) {
      o->u.next = pn_pool[cls];
      pn_pool[cls] = o;
      pn_pool_len[cls]++;
    } else free(o);
#endif
    pn_frees++;
  }
  if (stack != small) free(stack);
}

#ifdef PN_PAR
PN_HOT void pn_drop(pn_val v) {
  if (pn_is_imm(v)) return;
  uint32_t r = v->rc;
  if (r == PN_IMMORTAL) return;
  if (r < PN_MT) {
    if (r == 1) pn_free(v);
    else v->rc = r - 1;
  } else if (pn_dec_mt(v)) pn_free(v);
}
#else
PN_HOT void pn_drop(pn_val v) {
  if (pn_is_imm(v) || v->rc == PN_IMMORTAL) return;
  if (--v->rc == 0) pn_free(v);
}
#endif

/* ---- 構築 ---- */

/* ---- 大きな数 ----
   Int には上限がない(2026-12-19)。即値に入らない Int は PN_INT の箱で、絶対値を 2^32 進の桁で持つ。
   箱の n は桁の数、tag は負なら 1、桁は f の場所に下の桁から uint32_t で並べる(いちばん上の桁は 0 でない)。
   箱になるのは即値に入らない数だけ(入るなら必ず即値)なので、同じ数はいつも同じ形になる。
   GMP は使わない。stage0 の Bigint と同じ計算(あちらは 2^30 進) */
PN_HOT uint32_t *pn_limbs(pn_val o) { return (uint32_t *)(void *)o->f; }

PN_API pn_val pn_big_new(uint32_t n) {
  pn_val o = pn_alloc(PN_INT, (size_t)n * sizeof(uint32_t));
  o->n = n;
  memset(pn_limbs(o), 0, (size_t)n * sizeof(uint32_t));
  return o;
}

/* 計算の途中で、即値も箱も同じ形で読むための見方。d は buf を指すことがあるので、写さずに使う */
typedef struct {
  bool neg;
  uint32_t n;
  const uint32_t *d;
  uint32_t buf[2];
} pn_bv;

PN_API void pn_bv_of(pn_bv *v, pn_val x) {
  if (pn_is_imm(x)) {
    int64_t i = (int64_t)((intptr_t)(uintptr_t)x >> 2);
    uint64_t m = i < 0 ? -(uint64_t)i : (uint64_t)i;
    v->neg = i < 0;
    v->buf[0] = (uint32_t)m;
    v->buf[1] = (uint32_t)(m >> 32);
    v->n = v->buf[1] != 0 ? 2 : (v->buf[0] != 0 ? 1 : 0);
    v->d = v->buf;
  } else {
    v->neg = x->tag != 0;
    v->n = x->n;
    v->d = pn_limbs(x);
  }
}

/* 作った箱を、いちばん短い書き方にする: 上の 0 の桁を落とし、即値に入るなら即値にして箱を捨てる */
PN_API pn_val pn_big_norm(pn_val o, bool neg) {
  uint32_t *d = pn_limbs(o);
  uint32_t n = o->n;
  while (n > 0 && d[n - 1] == 0) n--;
  o->n = n;
  o->tag = (n != 0 && neg) ? 1 : 0;
  if (n <= 2) {
    uint64_t m = n == 0 ? 0 : (n == 1 ? d[0] : ((uint64_t)d[1] << 32 | d[0]));
    if (!neg && m <= (uint64_t)PN_IMM_MAX) { pn_drop(o); return pn_imm((int64_t)m, PN_IMM_INT); }
    if (neg && m <= (uint64_t)PN_IMM_MAX + 1) { pn_drop(o); return pn_imm(-(int64_t)(m - 1) - 1, PN_IMM_INT); }
  }
  return o;
}

/* Int は、ポインタに入るなら即値(確保しない)。入らないときだけ箱に入れる */
PN_HOT pn_val pn_int(int64_t i) {
  if (i >= PN_IMM_MIN && i <= PN_IMM_MAX) return pn_imm(i, PN_IMM_INT);
  uint64_t m = i < 0 ? -(uint64_t)i : (uint64_t)i;
  pn_val o = pn_big_new(2);
  pn_limbs(o)[0] = (uint32_t)m;
  pn_limbs(o)[1] = (uint32_t)(m >> 32);
  return pn_big_norm(o, i < 0);
}

/* Int を int64_t に。入らなければ false */
PN_API bool pn_int64_of(pn_val v, int64_t *out) {
  if (pn_is_imm(v)) { *out = (int64_t)((intptr_t)(uintptr_t)v >> 2); return true; }
  if (v->n > 2) return false;
  uint64_t m = v->n == 1 ? pn_limbs(v)[0] : ((uint64_t)pn_limbs(v)[1] << 32 | pn_limbs(v)[0]);
  if (v->tag == 0) { if (m > (uint64_t)INT64_MAX) return false; *out = (int64_t)m; }
  else { if (m > (uint64_t)INT64_MAX + 1) return false; *out = -(int64_t)(m - 1) - 1; }
  return true;
}

PN_API int pn_mag_cmp(const pn_bv *a, const pn_bv *b) {
  if (a->n != b->n) return a->n < b->n ? -1 : 1;
  for (uint32_t i = a->n; i-- > 0;)
    if (a->d[i] != b->d[i]) return a->d[i] < b->d[i] ? -1 : 1;
  return 0;
}

/* 符号つきで比べる */
PN_API int pn_big_cmp(const pn_bv *a, const pn_bv *b) {
  bool az = a->n == 0, bz = b->n == 0;
  int sa = az ? 0 : (a->neg ? -1 : 1), sb = bz ? 0 : (b->neg ? -1 : 1);
  if (sa != sb) return sa < sb ? -1 : 1;
  int c = pn_mag_cmp(a, b);
  return sa < 0 ? -c : c;
}

/* |a| + |b| */
PN_API pn_val pn_mag_add(const pn_bv *a, const pn_bv *b) {
  if (a->n < b->n) { const pn_bv *t = a; a = b; b = t; }
  pn_val o = pn_big_new(a->n + 1);
  uint32_t *r = pn_limbs(o);
  uint64_t c = 0;
  for (uint32_t i = 0; i < a->n; i++) {
    c += (uint64_t)a->d[i] + (i < b->n ? b->d[i] : 0);
    r[i] = (uint32_t)c;
    c >>= 32;
  }
  r[a->n] = (uint32_t)c;
  return o;
}

/* |a| - |b|(|a| >= |b|) */
PN_API pn_val pn_mag_sub(const pn_bv *a, const pn_bv *b) {
  pn_val o = pn_big_new(a->n);
  uint32_t *r = pn_limbs(o);
  uint64_t borrow = 0;
  for (uint32_t i = 0; i < a->n; i++) {
    uint64_t t = (uint64_t)a->d[i] - (i < b->n ? b->d[i] : 0) - borrow;
    r[i] = (uint32_t)t;
    borrow = (t >> 32) & 1;
  }
  return o;
}

/* a ± b(sub なら b の符号を逆にして足す) */
PN_API pn_val pn_big_addsub(const pn_bv *a, const pn_bv *b, bool sub) {
  bool bneg = b->neg != sub;
  if (a->neg == bneg) return pn_big_norm(pn_mag_add(a, b), a->neg);
  if (pn_mag_cmp(a, b) >= 0) return pn_big_norm(pn_mag_sub(a, b), a->neg);
  return pn_big_norm(pn_mag_sub(b, a), bneg);
}

PN_API pn_val pn_big_mul(const pn_bv *a, const pn_bv *b) {
  if (a->n == 0 || b->n == 0) return pn_int(0);
  pn_val o = pn_big_new(a->n + b->n);
  uint32_t *r = pn_limbs(o);
  for (uint32_t i = 0; i < a->n; i++) {
    uint64_t c = 0;
    for (uint32_t j = 0; j < b->n; j++) {
      c += (uint64_t)a->d[i] * b->d[j] + r[i + j];
      r[i + j] = (uint32_t)c;
      c >>= 32;
    }
    r[i + b->n] = (uint32_t)c;
  }
  return pn_big_norm(o, a->neg != b->neg);
}

/* 絶対値どうしの割り算(Knuth の算法 D。Hacker's Delight の divmnu と同じ形)。
   b は 0 でない。商と余りの箱(どちらも正、まだ短くしていない)を返す */
PN_API void pn_mag_divmod(const pn_bv *a, const pn_bv *b, pn_val *qo, pn_val *ro) {
  uint32_t m = a->n, n = b->n;
  if (pn_mag_cmp(a, b) < 0) {
    *qo = pn_big_new(0);
    *ro = pn_big_new(m);
    memcpy(pn_limbs(*ro), a->d, (size_t)m * sizeof(uint32_t));
    return;
  }
  pn_val q = pn_big_new(m - n + 1), r = pn_big_new(n);
  uint32_t *qd = pn_limbs(q), *rd = pn_limbs(r);
  if (n == 1) {
    uint64_t k = 0;
    for (uint32_t j = m; j-- > 0;) {
      uint64_t t = k << 32 | a->d[j];
      qd[j] = (uint32_t)(t / b->d[0]);
      k = t % b->d[0];
    }
    rd[0] = (uint32_t)k;
    *qo = q; *ro = r;
    return;
  }
  /* 割る数のいちばん上の桁の最上位ビットが立つまで、両方を左へずらす */
  int s = __builtin_clz(b->d[n - 1]);
  pn_val vo = pn_big_new(n), uo = pn_big_new(m + 1);
  uint32_t *vn = pn_limbs(vo), *un = pn_limbs(uo);
  for (uint32_t i = n - 1; i > 0; i--) vn[i] = (b->d[i] << s) | (s ? b->d[i - 1] >> (32 - s) : 0);
  vn[0] = b->d[0] << s;
  un[m] = s ? a->d[m - 1] >> (32 - s) : 0;
  for (uint32_t i = m - 1; i > 0; i--) un[i] = (a->d[i] << s) | (s ? a->d[i - 1] >> (32 - s) : 0);
  un[0] = a->d[0] << s;
  const uint64_t B = (uint64_t)1 << 32;
  for (uint32_t j = m - n + 1; j-- > 0;) {
    uint64_t num = (uint64_t)un[j + n] << 32 | un[j + n - 1];
    uint64_t qhat = num / vn[n - 1], rhat = num % vn[n - 1];
    while (qhat >= B || qhat * vn[n - 2] > (rhat << 32 | un[j + n - 2])) {
      qhat--;
      rhat += vn[n - 1];
      if (rhat >= B) break;
    }
    int64_t k = 0, t;
    for (uint32_t i = 0; i < n; i++) {
      uint64_t p = qhat * vn[i];
      t = (int64_t)un[i + j] - k - (int64_t)(p & 0xFFFFFFFFu);
      un[i + j] = (uint32_t)t;
      k = (int64_t)(p >> 32) - (t >> 32);
    }
    t = (int64_t)un[j + n] - k;
    un[j + n] = (uint32_t)t;
    if (t < 0) { /* 引きすぎた。1 つ減らして足し戻す */
      qhat--;
      uint64_t c = 0;
      for (uint32_t i = 0; i < n; i++) {
        c += (uint64_t)un[i + j] + vn[i];
        un[i + j] = (uint32_t)c;
        c >>= 32;
      }
      un[j + n] += (uint32_t)c;
    }
    qd[j] = (uint32_t)qhat;
  }
  for (uint32_t i = 0; i < n; i++) rd[i] = (un[i] >> s) | (s ? un[i + 1] << (32 - s) : 0);
  pn_drop(vo);
  pn_drop(uo);
  *qo = q; *ro = r;
}

/* ユークリッドの割り算(余りはいつも 0 以上)。want_q なら商、でなければ余り。b は 0 でない */
PN_API pn_val pn_big_divmod(const pn_bv *a, const pn_bv *b, bool want_q) {
  pn_val q, r;
  pn_mag_divmod(a, b, &q, &r);
  bool rzero = true;
  for (uint32_t i = 0; i < r->n; i++) if (pn_limbs(r)[i] != 0) { rzero = false; break; }
  if (!a->neg || rzero) {
    /* 切り捨ての答えがそのままユークリッドの答え */
    if (want_q) { pn_drop(r); return pn_big_norm(q, a->neg != b->neg); }
    pn_drop(q);
    return pn_big_norm(r, false);
  }
  /* a が負で余りがある: 余りは |b| - r、商は(b > 0 なら)-(q + 1)、(b < 0 なら)q + 1 */
  if (want_q) {
    pn_drop(r);
    pn_bv qv, one;
    pn_bv_of(&qv, q);
    pn_bv_of(&one, pn_imm(1, PN_IMM_INT));
    pn_val q1 = pn_mag_add(&qv, &one);
    pn_drop(q);
    return pn_big_norm(q1, !b->neg);
  }
  pn_drop(q);
  pn_bv rv;
  pn_bv_of(&rv, r);
  rv.neg = false;
  pn_val m = pn_mag_sub(b, &rv);
  pn_drop(r);
  return pn_big_norm(m, false);
}

/* 10 進の文字列にする。buf は呼ぶ側で free する */
PN_API char *pn_big_str(pn_val v) {
  uint32_t n = v->n;
  size_t cap = (size_t)n * 10 + 3;
  char *out = malloc(cap);
  if (out == nullptr) pn_fail("メモリが足りません");
  uint32_t *t = malloc((size_t)n * sizeof(uint32_t));
  if (t == nullptr) { free(out); pn_fail("メモリが足りません"); }
  memcpy(t, pn_limbs(v), (size_t)n * sizeof(uint32_t));
  char *p = out + cap - 1;
  *p = '\0';
  while (n > 0) {
    uint64_t k = 0;
    for (uint32_t j = n; j-- > 0;) {
      uint64_t x = k << 32 | t[j];
      t[j] = (uint32_t)(x / 1000000000u);
      k = x % 1000000000u;
    }
    while (n > 0 && t[n - 1] == 0) n--;
    for (int i = 0; i < 9 && (n > 0 || k != 0); i++) { *--p = (char)('0' + k % 10); k /= 10; }
  }
  if (v->tag) *--p = '-';
  free(t);
  memmove(out, p, strlen(p) + 1);
  return out;
}

/* 10 進の数字の列(先頭に - があってもよい)から、不滅の Int を作る。int64_t に入らない定数のため */
PN_API pn_val pn_const_big(const char *s) {
  bool neg = *s == '-';
  if (neg) s++;
  size_t len = strlen(s);
  pn_val o = pn_big_new((uint32_t)(len / 9 + 2));
  uint32_t *d = pn_limbs(o);
  uint32_t used = 0;
  for (size_t i = 0; i < len;) {
    uint32_t chunk = 0, mul = 1;
    for (int k = 0; k < 9 && i < len; k++, i++) { chunk = chunk * 10 + (uint32_t)(s[i] - '0'); mul *= 10; }
    uint64_t c = chunk;
    for (uint32_t j = 0; j < used; j++) {
      c += (uint64_t)d[j] * mul;
      d[j] = (uint32_t)c;
      c >>= 32;
    }
    if (c != 0) d[used++] = (uint32_t)c;
  }
  return pn_immortal(pn_big_norm(o, neg));
}

/* Char はいつも即値(スカラ値は 21 ビット) */
PN_HOT pn_val pn_char(int64_t c) { return pn_imm(c, PN_IMM_CHAR); }

/* xs の所有権はタプルへ移る */
#define pn_tuple(...) pn_tuple_n(PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))
PN_API pn_val pn_tuple_n(uint32_t n, pn_val *xs) {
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

/* pn_new(色, Red)、pn_new(二択, Up, x): 型の名前と構成子の名前で作る(sara の 色.Red、x -> 二択.Up)。
   生成するコードが、色_sum(和の番号)と 色_Red(タグ)を決めておく。中身を書かなければ () */
#define pn_new(SUM, CTOR, ...) PN_NEW##__VA_OPT__(_WITH)(SUM##_sum, SUM##_##CTOR __VA_OPT__(,) __VA_ARGS__)
#define PN_NEW(sum, tag) pn_inject_unit(sum, tag)
#define PN_NEW_WITH(sum, tag, x) pn_inject(sum, tag, x)
/* 標準の二択の Up () と Down () は、不滅の値を使い回す */
PN_HOT pn_val pn_inject_unit(uint8_t sum, uint8_t tag) {
  if (sum == PN_SUM_1) return tag == PN_TAG_1 ? pn_tag1_unit : pn_tag2_unit;
  return pn_inject(sum, tag, pn_unit);
}

/* 関数の値を作る。pn_closure(f_fn, x, y) の x と y は、関数が捕まえる値(所有権はクロージャへ移る) */
#define pn_closure(fn, ...) pn_closure_n(fn, PN_COUNT(__VA_ARGS__), PN_CAPS(__VA_ARGS__))
PN_API pn_val pn_closure_n(pn_fn fn, uint32_t n, pn_val *caps) {
  pn_val o = pn_alloc(PN_FUN, n * sizeof(pn_val));
  o->u.fn = fn;
  o->n = n;
  for (uint32_t i = 0; i < n; i++) o->f[i] = caps[i];
  return o;
}

/* ---- 定数(不滅) ---- */

PN_API pn_val pn_const_int(int64_t i) { return pn_immortal(pn_int(i)); } /* 即値ならそのまま */
PN_API pn_val pn_const_char(int64_t c) { return pn_char(c); }

/* pn_const_str("赤"): 長さは配列の大きさから(途中に \0 があってもよい) */
#define pn_const_str(s) pn_const_str_n(s, sizeof(s) - 1)
PN_API pn_val pn_const_str_n(const char *s, size_t len) {
  if (len > UINT32_MAX) pn_fail("文字列が長すぎます");
  pn_val o = pn_alloc(PN_STR, len + 1);
  o->n = (uint32_t)len;
  memcpy((char *)o->f, s, len);
  ((char *)o->f)[len] = '\0';
  return pn_immortal(o);
}

PN_API inline const char *pn_str_data(pn_val v) { return (const char *)v->f; }

/* ---- 分岐と射影 ---- */

PN_HOT uint8_t pn_tag(pn_val v) {
  if (pn_is_imm(v) || v->kind != PN_INJECT) pn_fail("タグのない値は分岐できません");
  return v->tag;
}

/* 値 v の、和 sum の中での札(借用)。その和の値でなければ止まる。色.Red と 形.Circle はどちらもタグ 1 なので、
   和の番号を見ないと、別の型の値で別の枝が動いてしまう */
#define pn_tag_of(v, SUM) pn_tag_in(v, SUM##_sum)
PN_HOT uint8_t pn_tag_in(pn_val v, uint8_t sum) {
  uint8_t t = pn_tag(v);
  if (v->sum != sum) pn_fail("合う枝がありません");
  return t;
}

/* 札だけ見れば足りるとき: 札を読んで、v を手放す */
#define pn_tag_take(v, SUM) pn_tag_take_in(v, SUM##_sum)
PN_HOT uint8_t pn_tag_take_in(pn_val v, uint8_t sum) {
  uint8_t t = pn_tag_in(v, sum);
  pn_drop(v);
  return t;
}

/* 値 v(借用)が、その構成子か: pn_is(v, 色, Red)。別の和の構成子が並ぶ分岐と、else のある分岐で使う。
   札のない値(数や束)なら止まる */
#define pn_is(v, SUM, CTOR) pn_is_in(v, SUM##_sum, SUM##_##CTOR)
PN_HOT bool pn_is_in(pn_val v, uint8_t sum, uint8_t tag) { return pn_tag(v) == tag && v->sum == sum; }

/* 条件ガードの腕は、どれか 1 本だけが成り立つ約束。holds は成り立った腕の数 */
PN_HOT void pn_one_arm(int holds) {
  if (holds > 1) pn_fail("2つの条件が同時に成り立ちました");
}

/* 借用。タグを持つ値 v が drop される前に dup すること */
PN_API inline pn_val pn_payload(pn_val v) { return v->f[0]; }

/* 構成子の値 v(所有)から、中身を取り出す(札はもう見てあること)。v の持ち主が 1 人なら、写さずに移す */
PN_HOT pn_val pn_unwrap(pn_val v) {
  pn_val x = v->f[0];
  if (v->rc == 1) v->f[0] = pn_unit;
  else pn_dup(x);
  pn_drop(v);
  return x;
}

/* 構成子が 1 つだけの和なら、分けることはないので、和の番号だけ確かめて取り出す */
#define pn_unwrap_only(v, SUM) pn_unwrap_in(v, SUM##_sum)
PN_HOT pn_val pn_unwrap_in(pn_val v, uint8_t sum) {
  (void)pn_tag_in(v, sum);
  return pn_unwrap(v);
}

/* 番号 i は 1 始まり(① が 1) */
PN_API pn_val pn_proj(pn_val t, uint32_t i) {
  if (pn_kind_of(t) != PN_TUPLE || i < 1 || i > t->n) pn_fail("射影できません");
  pn_val r = pn_dup(t->f[i - 1]);
  pn_drop(t);
  return r;
}

[[noreturn, gnu::noinline]] static void pn_open_fail(pn_val t, uint32_t n) {
  if (pn_kind_of(t) != PN_TUPLE) pn_fail("束でない値は開けません");
  char msg[128];
  snprintf(msg, sizeof msg, "束の成分の数が合いません: %u つの名前で、%u つの束を開こうとしました",
           (unsigned)n, (unsigned)t->n);
  pn_fail(msg);
}

/* 束を開く: t -> (x | y) |-> は pn_open(t, &x, &y)。成分は受け取った側の持ち物になり、t は手放す。
   使わない成分には nullptr を渡す。成分の数が名前の数と違えば止まる。t の持ち主が 1 人なら、成分を写さずに移す */
#define pn_open(t, ...) pn_open_n(t, PN_COUNT(__VA_ARGS__), (pn_val *[PN_COUNT(__VA_ARGS__) + 1]){ __VA_ARGS__ })
PN_HOT void pn_open_n(pn_val t, uint32_t n, pn_val *const *out) {
  if (pn_kind_of(t) != PN_TUPLE || t->n != n) pn_open_fail(t, n);
  bool only = t->rc == 1;
  for (uint32_t i = 0; i < n; i++) {
    if (out[i] == nullptr) continue;
    *out[i] = t->f[i];
    if (only) t->f[i] = pn_unit;
    else pn_dup(t->f[i]);
  }
  pn_drop(t);
}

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
#define pn_list(...) pn_list_n(PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))
PN_API pn_val pn_list_n(uint32_t n, pn_val *xs) {
  if (n == 0) return pn_nil;
  pn_val b = pn_buf(n);
  for (uint32_t i = 0; i < n; i++) b->f[i] = xs[i];
  b->u.i = 0;
  return pn_view(b, 0, n);
}

/* (h | t) -> (:)。h と t の所有権を受け取る */
PN_API pn_val pn_cons(pn_val h, pn_val t) {
  if (pn_kind_of(t) != PN_LIST) pn_fail("(:) の残りがリストではありません");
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
  if (pn_kind_of(v) != PN_LIST) pn_fail("(:)? はリストにだけ聞けます");
  return v->n > 0;
}

/* 空でないリスト xs(所有)を、先頭 *h と残り *rest(どちらも所有)に分ける */
PN_API void pn_uncons(pn_val xs, pn_val *h, pn_val *rest) {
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
  pn_uncons(xs, &hr[0], &hr[1]);
  return pn_tuple_n(2, hr);
}


/* ---- 呼び出し ---- */

/* 末尾呼び出しの印。即値(下位ビットが 1)とぶつからないよう、静的な値のアドレスにする */
static pn_obj pn_tailcall_mark;
#define PN_TAILCALL (&pn_tailcall_mark)

static PN_TLS pn_val pn_tail_f;
static PN_TLS pn_val pn_tail_a;

/* sara の定義は、そのまま C の関数(引数は 1 〜 PN_MAX_ARGS 個)にする。値として持ち回るときは、この形に変えておき、
   引数の数で元の形に戻して呼ぶ */
#define PN_MAX_ARGS 8
typedef void (*pn_anyfn)(void);
PN_HOT pn_val pn_call_any(pn_anyfn f, uint32_t n, const pn_val *a) {
  typedef pn_val V;
  switch (n) {
    case 1: return ((V (*)(V))f)(a[0]);
    case 2: return ((V (*)(V, V))f)(a[0], a[1]);
    case 3: return ((V (*)(V, V, V))f)(a[0], a[1], a[2]);
    case 4: return ((V (*)(V, V, V, V))f)(a[0], a[1], a[2], a[3]);
    case 5: return ((V (*)(V, V, V, V, V))f)(a[0], a[1], a[2], a[3], a[4]);
    case 6: return ((V (*)(V, V, V, V, V, V))f)(a[0], a[1], a[2], a[3], a[4], a[5]);
    case 7: return ((V (*)(V, V, V, V, V, V, V))f)(a[0], a[1], a[2], a[3], a[4], a[5], a[6]);
    default: return ((V (*)(V, V, V, V, V, V, V, V))f)(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7]);
  }
}

/* 定義への末尾呼び出し(pn_tail)が、渡す値を置く所。pn_tail_f が nullptr のとき、これを使う */
static PN_TLS pn_anyfn pn_tail_fn;
static PN_TLS uint32_t pn_tail_n;
static PN_TLS pn_val pn_tail_args[PN_MAX_ARGS];

#ifdef PN_LIB
/* スタックの床。これより下(スタックは下へ伸びる)へ行く呼び出しは、スタックを継ぎ足すか(PN_HAVE_GROW)、あふれる前に止める。
   スレッドごとに、最初の呼び出しで決める。継ぎ足した切れ端の上では、その切れ端の床になる */
static PN_TLS uintptr_t pn_stack_floor;
PN_API inline bool pn_stack_low(void) { return (uintptr_t)__builtin_frame_address(0) < pn_stack_floor; }
PN_API pn_val pn_grow_apply(pn_val f, pn_val a);
PN_API pn_val pn_grow_call(pn_anyfn fn, uint32_t n, const pn_val *args);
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

/* 呼び合う定義どうし(even と odd など)の末尾呼び出し: return pn_tail(odd, x); */
#define pn_tail(f, ...) pn_tail_to((pn_anyfn)(f), PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))
PN_API inline pn_val pn_tail_to(pn_anyfn fn, uint32_t n, const pn_val *args) {
  pn_tail_f = nullptr;
  pn_tail_fn = fn;
  pn_tail_n = n;
  for (uint32_t i = 0; i < n; i++) pn_tail_args[i] = args[i];
  return PN_TAILCALL;
}

/* 関数の本体が、捕まえた i 番目の値を自分のものにする。関数を持っているのが呼び出しだけ(rc が 1)なら、
   呼んだあとすぐ捨てられるので、写さずに移す(あとに () を置いておく)。共有されていれば dup する。
   こうしないと、rev acc のように捕まえて渡し続ける値が、いつも共有に見えて、リストを毎回写すことになる */
PN_HOT pn_val pn_take(pn_obj *clo, uint32_t i) {
  if (clo->rc == 1) {
    pn_val v = clo->f[i];
    clo->f[i] = pn_unit;
    return v;
  }
  return pn_dup(clo->f[i]);
}

/* f と a の所有権を受け取る。f が nullptr なら、pn_tail が置いた定義を呼ぶ */
PN_API pn_val pn_apply(pn_val f, pn_val a) {
  if (pn_stack_low() || pn_depth_low()) return pn_grow_apply(f, a);
  pn_depth_in();
  for (;;) {
    pn_val r;
    if (f == nullptr) {
      r = pn_call_any(pn_tail_fn, pn_tail_n, pn_tail_args);
    } else {
      if (pn_kind_of(f) != PN_FUN) pn_fail("関数でない値を呼びました");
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

/* 関数が末尾呼び出しで終わっていたら、答えが出るまで続きを呼ぶ */
PN_HOT pn_val pn_run(pn_bounce r) {
  return r != PN_TAILCALL ? r : pn_apply(pn_tail_f, pn_tail_a);
}

#ifdef PN_LIB
/* ライブラリでの定義の呼び出し: pn_call(f, a, b)。呼ぶ前にスタックの残りを見る(プログラムでは f(a, b) とそのまま呼ぶ) */
#define pn_call(f, ...) pn_call_n((pn_anyfn)(f), PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))
PN_API inline pn_val pn_call_n(pn_anyfn fn, uint32_t n, const pn_val *args) {
  if (pn_stack_low() || pn_depth_low()) return pn_grow_call(fn, n, args);
  pn_depth_in();
  pn_val r = pn_call_any(fn, n, args);
  pn_depth_out();
  return pn_run(r);
}
#endif

/* 定義 f を値として使えるようにする(生成するコードが、値として使う定義の後ろに PN_VALUE_n(f) と書く。n は引数の数)。
   sara の関数は 1 つずつ引数を受けるので、f に i 個渡したあとの関数 f_with1、f_with2 … を作る。
   pn_value(f) は、まだ何も渡していない f(確保しない、不滅の値)。pn_closure(f_with1, a) は、a だけ渡した f */
#define pn_value(f) (&f##_with0)
#define PN_VALUE_OBJ(f, first) \
  [[maybe_unused]] static pn_obj f##_with0 = { .rc = PN_IMMORTAL, .kind = PN_FUN, .cls = PN_POOL_NONE, .u = { .fn = first } };
#define PN_TAKE_1(c) pn_take(c, 0)
#define PN_TAKE_2(c) PN_TAKE_1(c), pn_take(c, 1)
#define PN_TAKE_3(c) PN_TAKE_2(c), pn_take(c, 2)
#define PN_TAKE_4(c) PN_TAKE_3(c), pn_take(c, 3)
#define PN_TAKE_5(c) PN_TAKE_4(c), pn_take(c, 4)
#define PN_TAKE_6(c) PN_TAKE_5(c), pn_take(c, 5)
#define PN_TAKE_7(c) PN_TAKE_6(c), pn_take(c, 6)
#define PN_LAST(f, i) static pn_val f##_with##i(pn_obj *c, pn_val x) { return f(PN_TAKE_##i(c), x); }
#define PN_STEP(f, i, next) \
  static pn_val f##_with##i(pn_obj *c, pn_val x) { return pn_closure(f##_with##next, PN_TAKE_##i(c), x); }
#define PN_FIRST(f) \
  static pn_val f##_first(pn_obj *, pn_val x) { return pn_closure(f##_with1, x); } PN_VALUE_OBJ(f, f##_first)
#define PN_VALUE_1(f) static pn_val f##_first(pn_obj *, pn_val x) { return f(x); } PN_VALUE_OBJ(f, f##_first)
#define PN_VALUE_2(f) PN_LAST(f, 1) PN_FIRST(f)
#define PN_VALUE_3(f) PN_LAST(f, 2) PN_STEP(f, 1, 2) PN_FIRST(f)
#define PN_VALUE_4(f) PN_LAST(f, 3) PN_STEP(f, 2, 3) PN_STEP(f, 1, 2) PN_FIRST(f)
#define PN_VALUE_5(f) PN_LAST(f, 4) PN_STEP(f, 3, 4) PN_STEP(f, 2, 3) PN_STEP(f, 1, 2) PN_FIRST(f)
#define PN_VALUE_6(f) PN_LAST(f, 5) PN_STEP(f, 4, 5) PN_STEP(f, 3, 4) PN_STEP(f, 2, 3) PN_STEP(f, 1, 2) PN_FIRST(f)
#define PN_VALUE_7(f) \
  PN_LAST(f, 6) PN_STEP(f, 5, 6) PN_STEP(f, 4, 5) PN_STEP(f, 3, 4) PN_STEP(f, 2, 3) PN_STEP(f, 1, 2) PN_FIRST(f)
#define PN_VALUE_8(f) \
  PN_LAST(f, 7) PN_STEP(f, 6, 7) PN_STEP(f, 5, 6) PN_STEP(f, 4, 5) PN_STEP(f, 3, 4) PN_STEP(f, 2, 3) PN_STEP(f, 1, 2) \
  PN_FIRST(f)

#ifdef PN_LIB
/* ---- スタックの継ぎ足し ----
   ライブラリは呼んだ側のスレッドのスタックで動く。末尾でない再帰が深くなって床に届いたら、
   ヒープ(mmap)から新しいスタックの切れ端を取り、その上で呼び出しを続ける。戻ったら切れ端を返す。
   床を見るのは pn_apply と pn_call の入口。深さは、切れ端の合計(PN_STACK_MAX)まで。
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
  int kind; /* 0: pn_apply(f, a)、1: 定義 fn(args[0 .. n)) */
  pn_val f, a, r;
  pn_anyfn fn;
  uint32_t n;
  const pn_val *args;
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
      rq->r = rq->kind == 0 ? pn_apply(rq->f, rq->a) : pn_call_n(rq->fn, rq->n, rq->args);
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
[[gnu::noinline]] PN_API pn_val pn_grow_call(pn_anyfn fn, uint32_t n, const pn_val *args) {
  pn_grow_req rq = {.kind = 1, .fn = fn, .n = n, .args = args};
  return pn_grow(&rq);
}
#  else
/* 継ぎ足せないとき: 床で止める */
PN_API pn_val pn_grow_apply([[maybe_unused]] pn_val f, [[maybe_unused]] pn_val a) { pn_fail("スタックがあふれました"); }
PN_API pn_val pn_grow_call([[maybe_unused]] pn_anyfn fn, [[maybe_unused]] uint32_t n, [[maybe_unused]] const pn_val *args) {
  pn_fail("スタックがあふれました");
}
#  endif
#endif

/* ---- 並列(PN_PAR) ----
   並列束 ( a | b | c ) のレーンは、仕様では互いに独立に計算する。sara2c --par は、重いレーン(呼び出しを含むもの)が
   2 つ以上ある束を、最初の重いレーンはその場で、あとのレーンは「レーン」(PN_TASK)にして、ほかのスレッドでも動かせるようにする:
     pn_val out = pn_fork(&lane, f_fn, x);   レーンを作る(まだ動かさない。作ったスレッドの「まだ渡していない列」に並ぶ)
     … 最初の重いレーンを計算する …
     pn_val v = pn_join(out);                答えを受け取る(だれも持っていかなければ、ここで動かす)
   - 渡す: 手の空いたスレッドがあるとき、レーンを作るところ(pn_fork)で、いちばん古い(外側の、大きい)まだ渡していないレーンを
     待ち行列に出す。出す数は 1 スレッドあたり、働き手の数まで貯まり、200 マイクロ秒ごとに 1 つ増える。小さいレーンを出しすぎて遅くならないように。
     出すときは、そのレーンが持つ値に、たどれる限り共有の印(PN_MT)を付ける。印の付いた値だけ、参照カウントを不可分の操作で数える。
   - 順番: エラーは、ふつうに左から右へ計算したときと同じものを報告する。その場で計算するレーンは、それより左がもう全部終わっているので、
     そのまま止まってよい。ほかのスレッドで動いたレーンのエラーは、レーンの答えとして持っておき、pn_join で左から順に受け取ったときに出す。
     止まらないレーンが左にあれば、右のレーンのエラーは出ない(ふつうに計算したときと同じ)。
   - 大域の定義の値は、計算したらすぐ不滅にする(どのスレッドからも読むだけになる。pn_global)。
   - スレッドの数は環境変数 PN_THREADS(main のスレッドを含む)。既定は CPU の数。1 なら、ほかのスレッドを作らない。 */
#ifdef PN_PAR
#include <signal.h>
#include <time.h>
#include <unistd.h>

static int64_t pn_par_gap_ns = 200 * 1000; /* 1 スレッドが続けて渡す間隔。試験では環境変数 PN_PAR_GAP(ナノ秒)で変える */

static pthread_mutex_t pn_q_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t pn_q_cond = PTHREAD_COND_INITIALIZER;
static pn_obj *pn_q_head, *pn_q_tail;          /* 待ち行列(錠で守る)。行列は、そのレーンへの参照を 1 つ持つ */
static int pn_par_workers;                     /* main のほかのスレッドの数 */
static atomic_int pn_hungry;                   /* 仕事を待っているスレッドの数(手の空いた働き手と、pn_join で待っているもの) */
static atomic_uint_fast64_t pn_allocs_g, pn_frees_g; /* 働き手の確保・解放の数(仕事が終わるたびに足す) */
static size_t pn_par_stack = (size_t)256 * 1024 * 1024;

/* まだ渡していないレーン。作ったスレッドのスタックの上にあり、関数と捕まえた値を持つだけ(確保しない)。
   渡すときに初めて、クロージャとレーンの値(PN_TASK)を作る */
#define PN_LANE_CAPS 8
typedef struct pn_lane pn_lane;
struct pn_lane {
  pn_fn fn;
  uint32_t nc;
  pn_val caps[PN_LANE_CAPS];
  pn_val clo;      /* 捕まえた値が PN_LANE_CAPS より多いときだけ、先に作ったクロージャ */
  pn_val task;     /* 渡したあとのレーンの値(自分の参照)。渡していなければ nullptr */
  pn_lane *prev, *next;
};

static PN_TLS pn_lane *pn_latent_head, *pn_latent_tail; /* まだ渡していないレーン。古い順 */
static PN_TLS int64_t pn_bucket_at;                     /* 渡せる数を最後に足した時刻(ナノ秒) */
static PN_TLS int64_t pn_tokens = -1;                   /* いま渡せる数(-1 はまだ決めていない) */
static PN_TLS uint32_t pn_poll_count;
static PN_TLS uintptr_t pn_stack_base;                  /* このスレッドのスタックの始まり(おおよそ) */

PN_API int64_t pn_now_ns(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (int64_t)ts.tv_sec * 1000000000 + ts.tv_nsec;
}
/* v からたどれる値に、共有の印を付ける(もう印のあるもの、不滅のものの先はたどらない)。
   印のない値は、このスレッドしか触らないので、ふつうに書いてよい */
PN_API void pn_share(pn_val v) {
  pn_val small[32];
  pn_val *stack = small;
  size_t cap = 32, top = 0;
  stack[top++] = v;
  while (top > 0) {
    pn_val o = stack[--top];
    if (o == nullptr || pn_is_imm(o) || o->rc >= PN_MT) continue;
    o->rc |= PN_MT;
    uint32_t from = 0, to = 0;
    if (o->kind == PN_TUPLE || o->kind == PN_INJECT || o->kind == PN_FUN) to = o->n;
    else if (o->kind == PN_LIST) to = o->f[0] != nullptr ? 1 : 0;
    else if (o->kind == PN_BUF) from = (uint32_t)o->u.i, to = o->n;
    for (uint32_t i = from; i < to; i++) {
      pn_val c = o->f[i];
      if (pn_is_imm(c) || c->rc >= PN_MT) continue;
      if (top == cap) {
        cap *= 2;
        pn_val *ns = stack == small ? malloc(cap * sizeof *stack) : realloc(stack, cap * sizeof *stack);
        if (ns == nullptr) pn_fail("メモリが足りません");
        if (stack == small) memcpy(ns, small, top * sizeof *stack);
        stack = ns;
      }
      stack[top++] = c;
    }
  }
  if (stack != small) free(stack);
}

/* 大域の定義の値を、中身ごと不滅にする(解放しない。live には数えない) */
PN_API pn_val pn_global(pn_val v) {
  pn_val small[32];
  pn_val *stack = small;
  size_t cap = 32, top = 0;
  stack[top++] = v;
  while (top > 0) {
    pn_val o = stack[--top];
    if (o == nullptr || pn_is_imm(o) || o->rc == PN_IMMORTAL) continue;
    o->rc = PN_IMMORTAL;
    pn_allocs--;
    uint32_t from = 0, to = 0;
    if (o->kind == PN_TUPLE || o->kind == PN_INJECT || o->kind == PN_FUN) to = o->n;
    else if (o->kind == PN_LIST) to = o->f[0] != nullptr ? 1 : 0;
    else if (o->kind == PN_BUF) from = (uint32_t)o->u.i, to = o->n;
    for (uint32_t i = from; i < to; i++) {
      if (pn_is_imm(o->f[i]) || o->f[i]->rc == PN_IMMORTAL) continue;
      if (top == cap) {
        cap *= 2;
        pn_val *ns = stack == small ? malloc(cap * sizeof *stack) : realloc(stack, cap * sizeof *stack);
        if (ns == nullptr) pn_fail("メモリが足りません");
        if (stack == small) memcpy(ns, small, top * sizeof *stack);
        stack = ns;
      }
      stack[top++] = o->f[i];
    }
  }
  if (stack != small) free(stack);
  return v;
}

PN_API void pn_latent_unlink(pn_lane *l) {
  if (l->prev != nullptr) l->prev->next = l->next; else pn_latent_head = l->next;
  if (l->next != nullptr) l->next->prev = l->prev; else pn_latent_tail = l->prev;
  l->prev = l->next = nullptr;
}

/* いちばん古いまだ渡していないレーンを、待ち行列に出す */
PN_API void pn_give_oldest(void) {
  pn_lane *l = pn_latent_head;
  pn_latent_unlink(l);
  pn_val clo = l->clo != nullptr ? l->clo : pn_closure_n(l->fn, l->nc, l->caps);
  l->clo = nullptr;
  pn_share(clo);
  pn_val t = pn_alloc(PN_TASK, sizeof(pn_task_rec));
  pn_task_rec *r = pn_task_of(t);
  r->clo = clo;
  r->result = nullptr;
  r->err = nullptr;
  r->qnext = nullptr;
  t->rc = PN_MT + 2; /* 自分と行列のぶん。まだほかのスレッドは見ていないので、ふつうに書いてよい */
  l->task = t;
  pthread_mutex_lock(&pn_q_lock);
  __atomic_store_n(&r->state, PN_T_QUEUED, __ATOMIC_RELAXED);
  if (pn_q_tail != nullptr) pn_task_of(pn_q_tail)->qnext = t; else pn_q_head = t;
  pn_q_tail = t;
  pthread_cond_signal(&pn_q_cond);
  pthread_mutex_unlock(&pn_q_lock);
}

/* レーンを作るところで呼ぶ。手の空いたスレッドがいれば、1 つ渡す。
   渡せる数は、1 スレッドあたり働き手の数まで貯まり、pn_par_gap_ns ごとに 1 つ増える(小さいレーンを出しすぎない。
   はじめは働き手の数だけあるので、( a | b | c | d ) の 3 つは、すぐ渡せる) */
PN_API void pn_par_poll(void) {
  if (atomic_load_explicit(&pn_hungry, memory_order_relaxed) <= 0) return;
  if (pn_poll_count > 0) {
    pn_poll_count--;
    return;
  }
  if (pn_par_gap_ns <= 0) {
    pn_give_oldest();
    return;
  }
  int64_t now = pn_now_ns();
  if (pn_tokens < 0) {
    pn_tokens = pn_par_workers;
    pn_bucket_at = now;
  } else if (now - pn_bucket_at >= pn_par_gap_ns) {
    int64_t add = (now - pn_bucket_at) / pn_par_gap_ns;
    pn_tokens = pn_tokens + add > pn_par_workers ? pn_par_workers : pn_tokens + add;
    pn_bucket_at += add * pn_par_gap_ns;
  }
  if (pn_tokens == 0) {
    pn_poll_count = 7; /* 時刻を見るのは 8 回に 1 回 */
    return;
  }
  pn_tokens--;
  pn_give_oldest();
}

/* レーンを作る。fn は () を受けてレーンの値を返す関数、caps[0 .. nc) はそれが捕まえる値(所有)。
   l はこの呼び出し元のスタックの上に置く。返す値は l を指す印で、pn_join に渡す */
#define pn_fork(lane, fn, ...) pn_fork_n(lane, fn, PN_COUNT(__VA_ARGS__), PN_CAPS(__VA_ARGS__))
PN_API pn_val pn_fork_n(pn_lane *l, pn_fn fn, uint32_t nc, pn_val *caps) {
  l->fn = fn;
  l->nc = nc;
  l->clo = nullptr;
  l->task = nullptr;
  if (nc > PN_LANE_CAPS) l->clo = pn_closure_n(fn, nc, caps);
  else for (uint32_t i = 0; i < nc; i++) l->caps[i] = caps[i];
  l->prev = pn_latent_tail;
  l->next = nullptr;
  if (pn_latent_tail != nullptr) pn_latent_tail->next = l; else pn_latent_head = l;
  pn_latent_tail = l;
  if (pn_par_workers > 0) pn_par_poll();
  return (pn_val)(void *)l;
}

/* 待ち行列からレーンを 1 つ取り出して、走っている印にする(錠を持って呼ぶ) */
PN_API pn_val pn_q_pop_locked(void) {
  pn_val t = pn_q_head;
  if (t == nullptr) return nullptr;
  pn_task_rec *r = pn_task_of(t);
  pn_q_head = r->qnext;
  if (pn_q_head == nullptr) pn_q_tail = nullptr;
  r->qnext = nullptr;
  __atomic_store_n(&r->state, PN_T_RUNNING, __ATOMIC_RELAXED);
  return t;
}

/* 働き手の確保・解放の数を、全体の数に足す */
PN_API void pn_par_flush(void) {
  atomic_fetch_add(&pn_allocs_g, pn_allocs);
  atomic_fetch_add(&pn_frees_g, pn_frees);
  pn_allocs = pn_frees = 0;
}

/* ほかのスレッドから持ってきたレーン t を動かす。エラーは、ここへ戻ってレーンの答えにする。行列の参照(t)を手放す */
PN_API void pn_par_run(pn_val t) {
  pn_task_rec *r = pn_task_of(t);
  sigjmp_buf jb;
  sigjmp_buf *saved_jb = pn_task_jb;
  pn_lane *saved_head = pn_latent_head, *saved_tail = pn_latent_tail;
  pn_latent_head = pn_latent_tail = nullptr;
  pn_task_jb = &jb;
  int state;
  if (sigsetjmp(jb, 1) == 0) { /* 1: シグナルのマスクも戻す(スタックがあふれたハンドラから戻ったとき) */
    pn_val clo = r->clo;
    r->clo = nullptr;
    r->result = pn_apply(clo, pn_unit);
    state = PN_T_DONE;
  } else {
    /* 途中で作った値は解放しない(エラーは、いずれプログラムを止める) */
    r->err = strdup(pn_task_msg);
    state = PN_T_FAILED;
  }
  pn_task_jb = saved_jb;
  pn_latent_head = saved_head;
  pn_latent_tail = saved_tail;
  /* 待っている側(pn_join)が参照を持っているので、ここでは解放されない */
  pn_drop(t);
  if (pn_par_workers > 0 && saved_jb == nullptr) pn_par_flush();
  __atomic_store_n(&r->state, state, __ATOMIC_RELEASE);
}

/* スタックの使った量(バイト、おおよそ)。手伝うかどうかの目安 */
PN_API size_t pn_stack_used(void) {
  uintptr_t here = (uintptr_t)__builtin_frame_address(0);
  return pn_stack_base > here ? pn_stack_base - here : 0;
}

/* まだ渡していないレーンを、クロージャを作らずにその場で動かす。
   関数が pn_take で取る入れ物は、スタックの上の仮のクロージャ(rc は 1 なので、値は移される)。取らなかった値は、呼んだあとに捨てる */
PN_HOT pn_val pn_lane_run(pn_lane *l) {
  union { pn_obj o; unsigned char raw[sizeof(pn_obj) + PN_LANE_CAPS * sizeof(pn_val)]; } cl;
  cl.o.rc = 1;
  cl.o.kind = PN_FUN;
  cl.o.tag = 0;
  cl.o.sum = 0;
  cl.o.cls = PN_POOL_NONE;
  cl.o.n = l->nc;
  cl.o.u.fn = l->fn;
  for (uint32_t i = 0; i < l->nc; i++) cl.o.f[i] = l->caps[i];
  pn_val r = l->fn(&cl.o, pn_unit);
  for (uint32_t i = 0; i < l->nc; i++) pn_drop(cl.o.f[i]);
  return pn_run(r);
}

/* レーンの答えを受け取る(pn_fork が返したもの)。だれも持っていかなければ、ここで動かす */
PN_API pn_val pn_join(pn_val lv) {
  pn_lane *l = (pn_lane *)(void *)lv;
  if (l->task == nullptr) {
    pn_latent_unlink(l);
    if (l->clo != nullptr) return pn_apply(l->clo, pn_unit);
    return pn_lane_run(l);
  }
  pn_val t = l->task;
  pn_task_rec *r = pn_task_of(t);
  /* 渡したもの。まだ行列にあれば取り戻して、ここで動かす */
  pthread_mutex_lock(&pn_q_lock);
  if (__atomic_load_n(&r->state, __ATOMIC_RELAXED) == PN_T_QUEUED) {
    pn_obj **pp = &pn_q_head, *prev = nullptr;
    while (*pp != t) prev = *pp, pp = &pn_task_of(*pp)->qnext;
    *pp = r->qnext;
    if (pn_q_tail == t) pn_q_tail = prev;
    r->qnext = nullptr;
    __atomic_store_n(&r->state, PN_T_RUNNING, __ATOMIC_RELAXED);
    pthread_mutex_unlock(&pn_q_lock);
    pn_val clo = r->clo;
    r->clo = nullptr;
    pn_drop(t); /* 行列のぶん */
    pn_drop(t); /* 自分のぶん */
    return pn_apply(clo, pn_unit);
  }
  pthread_mutex_unlock(&pn_q_lock);
  /* ほかのスレッドが動かしている。終わるまで、まだ渡していない自分のレーンを渡し、行列のレーンを手伝う */
  atomic_fetch_add(&pn_hungry, 1);
  while (pn_latent_head != nullptr) pn_give_oldest();
  bool help = pn_stack_used() < pn_par_stack / 4;
  unsigned spins = 0;
  while (__atomic_load_n(&r->state, __ATOMIC_ACQUIRE) < PN_T_DONE) {
    pn_val other = nullptr;
    if (help) {
      pthread_mutex_lock(&pn_q_lock);
      other = pn_q_pop_locked();
      pthread_mutex_unlock(&pn_q_lock);
    }
    if (other != nullptr) {
      atomic_fetch_sub(&pn_hungry, 1);
      pn_par_run(other);
      atomic_fetch_add(&pn_hungry, 1);
      spins = 0;
    } else if (++spins < 64) {
#if defined(__x86_64__) || defined(__i386__)
      __builtin_ia32_pause();
#endif
    } else {
      sched_yield();
    }
  }
  atomic_fetch_sub(&pn_hungry, 1);
  if (__atomic_load_n(&r->state, __ATOMIC_ACQUIRE) == PN_T_FAILED) {
    char msg[512];
    snprintf(msg, sizeof msg, "%s", r->err);
    pn_drop(t);
    pn_fail(msg);
  }
  pn_val v = r->result;
  r->result = nullptr;
  pn_drop(t);
  return v;
}

static void *pn_worker(void *arg) {
  (void)arg;
  pn_stack_base = (uintptr_t)__builtin_frame_address(0);
  /* スタックがあふれたときのハンドラは、このスレッドの別のスタックで動く */
  static PN_TLS char altstack[64 * 1024];
  stack_t ss = {.ss_sp = altstack, .ss_size = sizeof altstack, .ss_flags = 0};
  sigaltstack(&ss, nullptr);
  for (;;) {
    pthread_mutex_lock(&pn_q_lock);
    pn_val t;
    while ((t = pn_q_pop_locked()) == nullptr) {
      atomic_fetch_add(&pn_hungry, 1);
      pthread_cond_wait(&pn_q_cond, &pn_q_lock);
      atomic_fetch_sub(&pn_hungry, 1);
    }
    pthread_mutex_unlock(&pn_q_lock);
    pn_par_run(t);
  }
  return nullptr;
}

/* 働き手のスレッドを作る(pn_init から)。スタックは main と同じ大きさにする(末尾でない再帰の深さを同じにするため) */
PN_API void pn_par_start(size_t stack) {
  pn_stack_base = (uintptr_t)__builtin_frame_address(0);
  if (stack != 0) pn_par_stack = stack;
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  const char *e = getenv("PN_THREADS");
  if (e != nullptr && *e != '\0') n = strtol(e, nullptr, 10);
  if (n < 1) n = 1;
  if (n > 256) n = 256;
  const char *gap = getenv("PN_PAR_GAP");
  if (gap != nullptr && *gap != '\0') pn_par_gap_ns = strtoll(gap, nullptr, 10);
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr, pn_par_stack);
  for (long i = 1; i < n; i++) {
    pthread_t th;
    if (pthread_create(&th, &attr, pn_worker, nullptr) != 0) break;
    pthread_detach(th);
    pn_par_workers++;
  }
  pthread_attr_destroy(&attr);
}
#endif

/* ---- 算術 ---- */

[[noreturn]] static void pn_arg_error(const char *op) {
#if defined(PN_LIB) || defined(PN_PAR)
  char msg[128];
  snprintf(msg, sizeof msg, "演算の引数が合いません: %s", op);
  pn_fail(msg);
#endif
  fflush(stdout);
  fprintf(stderr, "実行時エラー: 演算の引数が合いません: %s\n", op);
  exit(1);
}

/* 算術。どちらも即値なら int64_t で計算し、あふれたら(またはどちらかが大きな数なら)大きな数で計算する。
   Int には上限がないので、あふれで止まることはない(2026-12-19)。0 で割ったときだけ止まる */
enum pn_arith_op { PN_OP_ADD, PN_OP_SUB, PN_OP_MUL, PN_OP_DIV, PN_OP_MOD };

[[gnu::noinline]] PN_API pn_val pn_arith_big(enum pn_arith_op op, pn_val a, pn_val b) {
  pn_bv x, y;
  pn_bv_of(&x, a);
  pn_bv_of(&y, b);
  pn_val r;
  switch (op) {
    case PN_OP_ADD: r = pn_big_addsub(&x, &y, false); break;
    case PN_OP_SUB: r = pn_big_addsub(&x, &y, true); break;
    case PN_OP_MUL: r = pn_big_mul(&x, &y); break;
    default:
      if (y.n == 0) pn_fail("0 で割りました");
      r = pn_big_divmod(&x, &y, op == PN_OP_DIV);
      break;
  }
  pn_drop(a);
  pn_drop(b);
  return r;
}

#define PN_ARITH(NAME, OPNAME, OP, BODY)                              \
  PN_API pn_val NAME(pn_val a, pn_val b) {                            \
    if (pn_kind_of(a) != PN_INT || pn_kind_of(b) != PN_INT)           \
      pn_arg_error(OPNAME);                                           \
    if (!pn_both_int_imm(a, b)) return pn_arith_big(OP, a, b);        \
    int64_t x = pn_ival(a), y = pn_ival(b), r = 0;                    \
    BODY                                                              \
    return pn_int(r);                                                 \
  }

/* a と b がどちらも Int の即値か */
PN_HOT bool pn_both_int_imm(pn_val a, pn_val b) {
  return ((((uintptr_t)a ^ PN_IMM_INT) | ((uintptr_t)b ^ PN_IMM_INT)) & PN_IMM_MASK) == 0;
}

PN_ARITH(pn_add_any, "add", PN_OP_ADD, if (ckd_add(&r, x, y)) return pn_arith_big(PN_OP_ADD, a, b);)
PN_ARITH(pn_sub_any, "sub", PN_OP_SUB, if (ckd_sub(&r, x, y)) return pn_arith_big(PN_OP_SUB, a, b);)

/* 即値どうしの足し算と引き算は、印の付いたまま計算する((x<<2|1) + (y<<2|1) - 1 = (x+y)<<2|1)。
   印の付いた形であふれなければ、答えも即値に入る。あふれたら(即値の外。大きな数の箱に入れる)、ふつうの道へ */
PN_HOT pn_val pn_add(pn_val a, pn_val b) {
  intptr_t r;
  if (pn_both_int_imm(a, b) && !__builtin_add_overflow((intptr_t)a, (intptr_t)b - 1, &r)) return (pn_val)r;
  return pn_add_any(a, b);
}
PN_HOT pn_val pn_sub(pn_val a, pn_val b) {
  intptr_t r;
  if (pn_both_int_imm(a, b) && !__builtin_sub_overflow((intptr_t)a, (intptr_t)b - 1, &r)) return (pn_val)r;
  return pn_sub_any(a, b);
}
PN_ARITH(pn_mul, "mul", PN_OP_MUL, if (ckd_mul(&r, x, y)) return pn_arith_big(PN_OP_MUL, a, b);)
/* ユークリッドの割り算: x = y·q + r、0 <= r < |y|。余りはいつも 0 以上(数学の mod と同じ。stage0 と同じ)。
   即値は int64_t の端に届かないので、INT64_MIN / -1 は起きない */
PN_ARITH(pn_div, "div", PN_OP_DIV,
         if (y == 0) pn_fail("0 で割りました");
         r = (y == -1) ? -x : x / y;
         int64_t m = (y == -1) ? 0 : x % y;
         if (m < 0) r = (y > 0) ? r - 1 : r + 1;)
PN_ARITH(pn_mod, "mod", PN_OP_MOD,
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
    /* 即値どうしは、ポインタが同じなら同じ値。即値と箱は等しくなりえない(入る Int はいつも即値) */
    if (pn_is_imm(a) || pn_is_imm(b)) {
      if (!pn_is_imm(a) && a->kind == PN_FUN) pn_fail("関数は比べられません");
      if (!pn_is_imm(b) && b->kind == PN_FUN) pn_fail("関数は比べられません");
      return a == b;
    }
    if (a->kind == PN_FUN || b->kind == PN_FUN) pn_fail("関数は比べられません");
    if (a->kind != b->kind) return false;
    switch (a->kind) {
      case PN_INT:
        return a->tag == b->tag && a->n == b->n && memcmp(pn_limbs(a), pn_limbs(b), (size_t)a->n * sizeof(uint32_t)) == 0;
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
      case PN_TASK:
      case PN_BUF: break;
    }
    pn_fail("比べられない値です");
  }
}

/* 大小(借用) */
PN_API bool pn_less(pn_val a, pn_val b) {
  bool r;
  enum pn_kind ka = pn_kind_of(a), kb = pn_kind_of(b);
  if (ka == PN_INT && kb == PN_INT) {
    pn_bv x, y;
    pn_bv_of(&x, a);
    pn_bv_of(&y, b);
    r = pn_big_cmp(&x, &y) < 0;
  }
  else if (ka == PN_STR && kb == PN_STR) r = pn_str_cmp(a, b) < 0;
  else pn_arg_error("lt");
  return r;
}

/* 比べて bool にする。pn_lt と pn_eq は見るだけ(借用)、_drop の付くほうは、比べてから 2 つとも手放す。
   Int の即値どうしは、印の付いたまま比べられる(同じ印なので、大小も同じ)。即値は捨てなくてよい */
PN_HOT bool pn_lt(pn_val a, pn_val b) {
  if (pn_both_int_imm(a, b)) return (intptr_t)a < (intptr_t)b;
  return pn_less(a, b);
}
PN_HOT bool pn_eq(pn_val a, pn_val b) {
  if (pn_both_int_imm(a, b)) return a == b;
  return pn_equal(a, b);
}
PN_API bool pn_lt_drop_any(pn_val a, pn_val b) {
  bool r = pn_less(a, b);
  pn_drop(a);
  pn_drop(b);
  return r;
}
PN_API bool pn_eq_drop_any(pn_val a, pn_val b) {
  bool r = pn_equal(a, b);
  pn_drop(a);
  pn_drop(b);
  return r;
}
PN_HOT bool pn_lt_drop(pn_val a, pn_val b) {
  if (pn_both_int_imm(a, b)) return (intptr_t)a < (intptr_t)b;
  return pn_lt_drop_any(a, b);
}
PN_HOT bool pn_eq_drop(pn_val a, pn_val b) {
  if (pn_both_int_imm(a, b)) return a == b;
  return pn_eq_drop_any(a, b);
}


/* ---- 文字列をつなぐ ---- */

/* <s1, s2, …> -> concat。リストの所有権を受け取る。確保は 1 回(長さを先に数える) */
PN_API pn_val pn_concat(pn_val xs) {
  if (pn_kind_of(xs) != PN_LIST) pn_fail("concat は Str のリストを受けます");
  size_t len = 0;
  for (uint32_t i = 0; i < xs->n; i++) {
    pn_val s = pn_list_at(xs, i);
    if (pn_kind_of(s) != PN_STR) pn_fail("concat はリストの中の Str だけをつなぎます");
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
  if (pn_kind_of(c) != PN_CHAR) pn_arg_error("codePoint");
  int64_t i = pn_ival(c);
  pn_drop(c);
  return pn_int(i);
}

/* Char を 1 字の Str にする。所有権を受け取る */
PN_API pn_val pn_toStr(pn_val c) {
  if (pn_kind_of(c) != PN_CHAR) pn_arg_error("toStr");
  int64_t v = pn_ival(c);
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
  if (pn_kind_of(n) != PN_INT) pn_arg_error("fromCodePoint");
  if (!pn_is_imm(n)) { pn_drop(n); return nullptr; } /* 大きな数は範囲の外 */
  int64_t v = pn_ival(n);
  pn_drop(n);
  if (v < 0 || v > 0x10FFFF || (v >= 0xD800 && v <= 0xDFFF)) return nullptr;
  return pn_char(v);
}

/* Str の UTF-8 のバイト数。所有権を受け取る */
PN_API pn_val pn_lenBytes(pn_val s) {
  if (pn_kind_of(s) != PN_STR) pn_arg_error("lenBytes");
  int64_t n = s->n;
  pn_drop(s);
  return pn_int(n);
}

/* 空でない Str か(借用) */
PN_API bool pn_str_nonempty(pn_val v) {
  if (pn_kind_of(v) != PN_STR) pn_arg_error("unconsScalar");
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
  return pn_tuple_n(2, xs);
}

/* Str の [start, end) のバイトを切り出す。両端が字の切れ目にないとき、範囲の外のときは nullptr。
   s と span(束 (Int | Int))の所有権を受け取る */
PN_API pn_val pn_slice_span(pn_val s, pn_val span) {
  if (pn_kind_of(s) != PN_STR || pn_kind_of(span) != PN_TUPLE || span->n != 2
      || pn_kind_of(span->f[0]) != PN_INT || pn_kind_of(span->f[1]) != PN_INT) pn_arg_error("sliceSpan");
  /* 大きな数の端は範囲の外。-1 にして、下の確かめで落とす */
  int64_t a = pn_is_imm(span->f[0]) ? pn_ival(span->f[0]) : -1;
  int64_t b = pn_is_imm(span->f[1]) ? pn_ival(span->f[1]) : -1, n = s->n;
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
  switch (pn_kind_of(v)) {
    case PN_INT:
      if (pn_is_imm(v)) fprintf(o, "%" PRId64, pn_ival(v));
      else { char *s = pn_big_str(v); fputs(s, o); free(s); }
      break;
    case PN_CHAR: pn_show_char(o, pn_ival(v)); break;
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
      /* 構成子の名前は、生成するコードが作った表から。なければ「タグ3」のように番号 */
      const char *nm = pn_sum_names != nullptr && v->sum != 0 ? pn_sum_names[v->sum][v->tag] : nullptr;
      if (nm) fprintf(o, "%s ", nm);
      else fprintf(o, "タグ%u ", (unsigned)v->tag);
      pn_show(o, v->f[0]);
      break;
    }
    case PN_TASK:
    case PN_BUF: break;
  }
}

/* main の値を書いて、手放す */
PN_API void pn_print_main(pn_val v) {
  fputs("main = ", stdout);
  pn_show(stdout, v);
  fputc('\n', stdout);
  pn_drop(v);
}

/* ---- 起動と終了 ---- */

#if defined(PN_HAVE_SIGALTSTACK) && !defined(PN_LIB)
PN_API void pn_on_segv([[maybe_unused]] int sig) {
#  ifdef PN_PAR
  /* ほかのスレッドで動いているレーンなら、そのレーンのエラーにする(左のレーンが先に止まるなら、そちらを報告するため) */
  if (pn_task_jb != nullptr) {
    static const char m[] = "スタックがあふれました";
    memcpy(pn_task_msg, m, sizeof m);
    siglongjmp(*pn_task_jb, 1);
  }
#  endif
  static const char msg[] = "実行時エラー: スタックがあふれました\n";
  [[maybe_unused]] ssize_t w = write(2, msg, sizeof msg - 1);
  _exit(1);
}
#endif

/* names は、和の番号から構成子の名前の表を引く表 */
PN_API void pn_init(const char *const *const *names) {
  pn_sum_names = names;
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
#ifdef PN_PAR
#  ifdef PN_HAVE_SIGALTSTACK
  pn_par_start(rl.rlim_cur == RLIM_INFINITY ? 0 : (size_t)rl.rlim_cur);
#  else
  pn_par_start(0);
#  endif
#endif
  pn_unit = pn_immortal(pn_tuple_n(0, nullptr));
  pn_tag1_unit = pn_immortal(pn_inject(PN_SUM_1, PN_TAG_1, pn_unit));
  pn_tag2_unit = pn_immortal(pn_inject(PN_SUM_1, PN_TAG_2, pn_unit));
  pn_nil = pn_immortal(pn_view(nullptr, 0, 0));
}

/* PN_STATS=1 で確保・解放・live を表示する(そのとき live が 0 でなければ終了コード 2) */
PN_API int pn_finish(void) {
#ifndef PN_LIB
  /* 置き場に取っておいたものを返す(valgrind などで、残っているように見えないように)。
     --par の働き手の置き場は、プログラムが終わるときにそのまま残る */
  for (uint32_t c = 0; c <= PN_POOL_SLOTS; c++) {
    while (pn_pool[c] != nullptr) {
      pn_obj *o = pn_pool[c];
      pn_pool[c] = o->u.next;
      free(o);
    }
    pn_pool_len[c] = 0;
  }
#endif
#ifdef PN_PAR
  pn_allocs += atomic_load(&pn_allocs_g);
  pn_frees += atomic_load(&pn_frees_g);
#endif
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

/* 組やリストを返す公開関数が書いている途中の結果(malloc)。エラーで戻るときに手放す */
static PN_TLS int64_t *pn_lib_out;

/* エラーで入口に戻ったとき */
PN_API void pn_lib_error(char *err, size_t cap) {
  free(pn_lib_out);
  pn_lib_out = nullptr;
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

/* 結果の Int64 を取り出す(所有権を受け取る)。64 ビットに収まらなければエラー */
PN_API int64_t pn_lib_int64(pn_val v) {
  if (pn_kind_of(v) != PN_INT) pn_fail("結果が Int ではありません");
  int64_t i;
  if (!pn_int64_of(v, &i)) pn_fail("結果が Int64 に収まりません");
  pn_drop(v);
  return i;
}

/* 外から受け取った Int(上限なし)。n が 0 なら small そのもの。
   0 でなければ、絶対値を |n| 個の 2^32 進の桁 limbs(下の桁から)で持ち、n が負なら負の数 */
PN_API pn_val pn_lib_int_in(int64_t small, int32_t n, const uint32_t *limbs) {
  if (n == 0) return pn_int(small);
  uint32_t k = n < 0 ? (uint32_t)(-(int64_t)n) : (uint32_t)n;
  pn_val o = pn_big_new(k);
  memcpy(pn_limbs(o), limbs, (size_t)k * sizeof(uint32_t));
  return pn_big_norm(o, n < 0);
}

/* 結果の Int を渡す(所有権を受け取る)。int64_t に入れば *small に書いて *n = 0、*limbs = nullptr。
   入らなければ、絶対値の桁を malloc した配列に写して *limbs に(呼んだ側が free する)、桁数を *n に(負の数なら負) */
PN_API void pn_lib_int_out(pn_val v, int64_t *small, int32_t *n, uint32_t **limbs) {
  if (pn_kind_of(v) != PN_INT) pn_fail("結果が Int ではありません");
  int64_t i;
  if (pn_int64_of(v, &i)) {
    pn_drop(v);
    *small = i;
    *n = 0;
    *limbs = nullptr;
    return;
  }
  if (v->n > INT32_MAX) pn_fail("結果の Int が大きすぎて渡せません");
  uint32_t *p = malloc((size_t)v->n * sizeof(uint32_t));
  if (p == nullptr) pn_fail("メモリが足りません");
  memcpy(p, pn_limbs(v), (size_t)v->n * sizeof(uint32_t));
  *small = 0;
  *n = v->tag ? -(int32_t)v->n : (int32_t)v->n;
  *limbs = p;
  pn_drop(v);
}
/* ---- 組とリストの受け渡し ----
   境界では、値を int64_t の列に平らに並べる: Int64 は 1 語、組は成分を順に、リストは長さのあとに要素を順に。
   Int(上限なし)は、桁数 n の 1 語のあと、n が 0 なら値の 1 語、でなければ 2^32 進の桁を 1 語に 1 つずつ |n| 語(下の桁から)。
   n が負なら負の数。
   形の書き方(生成したコードが定数で渡す): "i" が Int、"q" が Int64、"L" と要素の形がリスト、"T" と成分の数と ";" と各成分の形が組。 */

/* 形を 1 つ読み飛ばす */
PN_API const char *pn_shape_skip(const char *d) {
  switch (*d++) {
    case 'i':
    case 'q': return d;
    case 'L': return pn_shape_skip(d);
    default: {
      uint32_t n = 0;
      while (*d != ';') n = n * 10 + (uint32_t)(*d++ - '0');
      d++;
      while (n-- > 0) d = pn_shape_skip(d);
      return d;
    }
  }
}

/* 形が 1 語も使わないか(() と、() だけの組) */
PN_API bool pn_shape_empty(const char *d) {
  if (*d++ != 'T') return false;
  uint32_t n = 0;
  while (*d != ';') n = n * 10 + (uint32_t)(*d++ - '0');
  d++;
  for (; n > 0; n--, d = pn_shape_skip(d))
    if (!pn_shape_empty(d)) return false;
  return true;
}

PN_API int64_t pn_lib_word(const int64_t **at, const int64_t *end) {
  if (*at == end) pn_fail("渡された値が途中で終わっています");
  return *(*at)++;
}

PN_API pn_val pn_lib_read_int(const int64_t **at, const int64_t *end) {
  int64_t n = pn_lib_word(at, end);
  if (n == 0) return pn_int(pn_lib_word(at, end));
  if (n < -(int64_t)(end - *at) || n > (int64_t)(end - *at) || n < -INT32_MAX || n > INT32_MAX)
    pn_fail("渡された Int の桁数が正しくありません");
  uint32_t k = n < 0 ? (uint32_t)-n : (uint32_t)n;
  pn_val o = pn_big_new(k);
  for (uint32_t j = 0; j < k; j++) {
    int64_t limb = pn_lib_word(at, end);
    if (limb < 0 || limb > (int64_t)UINT32_MAX) pn_fail("渡された Int の桁が正しくありません");
    pn_limbs(o)[j] = (uint32_t)limb;
  }
  return pn_big_norm(o, n < 0);
}

/* at から 1 つの値を作る(所有)。途中で止まっても、確保した値は pn_live からたどって解放される(中身は見ない) */
PN_API pn_val pn_lib_read(const char **d, const int64_t **at, const int64_t *end) {
  switch (*(*d)++) {
    case 'i': return pn_lib_read_int(at, end);
    case 'q': return pn_int(pn_lib_word(at, end));
    case 'L': {
      const char *item = *d;
      *d = pn_shape_skip(item);
      int64_t n = pn_lib_word(at, end);
      if (n < 0 || n > (int64_t)(UINT32_MAX / 2) || (n > end - *at && !pn_shape_empty(item)))
        pn_fail("渡されたリストの長さが正しくありません");
      if (n == 0) return pn_nil;
      pn_val b = pn_buf((uint32_t)n);
      for (int64_t k = 0; k < n; k++) {
        const char *e = item;
        b->f[k] = pn_lib_read(&e, at, end);
      }
      b->u.i = 0;
      return pn_view(b, 0, (uint32_t)n);
    }
    default: {
      uint32_t n = 0;
      while (**d != ';') n = n * 10 + (uint32_t)(*(*d)++ - '0');
      (*d)++;
      if (n == 0) return pn_dup(pn_unit);
      pn_val t = pn_alloc(PN_TUPLE, n * sizeof(pn_val));
      t->n = n;
      for (uint32_t k = 0; k < n; k++) t->f[k] = pn_lib_read(d, at, end);
      return t;
    }
  }
}

typedef struct { size_t len, cap; } pn_wbuf;

PN_API void pn_lib_put(pn_wbuf *w, int64_t x) {
  if (w->len == w->cap) {
    size_t cap = w->cap * 2 + 16;
    int64_t *p = cap > SIZE_MAX / sizeof(int64_t) ? nullptr : realloc(pn_lib_out, cap * sizeof(int64_t));
    if (p == nullptr) pn_fail("結果を渡すためのメモリが足りません");
    pn_lib_out = p;
    w->cap = cap;
  }
  pn_lib_out[w->len++] = x;
}

/* v(借用)を、形のとおりに pn_lib_out へ書く。型の検査は限られるので、形が違えばここで止める */
PN_API void pn_lib_write(const char **d, pn_val v, pn_wbuf *w) {
  switch (*(*d)++) {
    case 'i': {
      if (pn_kind_of(v) != PN_INT) pn_fail("結果が、シグネチャの形と違います(Int ではありません)");
      int64_t i;
      if (pn_int64_of(v, &i)) {
        pn_lib_put(w, 0);
        pn_lib_put(w, i);
        return;
      }
      if (v->n > INT32_MAX) pn_fail("結果の Int が大きすぎて渡せません");
      pn_lib_put(w, v->tag ? -(int64_t)v->n : (int64_t)v->n);
      for (uint32_t j = 0; j < v->n; j++) pn_lib_put(w, (int64_t)pn_limbs(v)[j]);
      return;
    }
    case 'q': {
      if (pn_kind_of(v) != PN_INT) pn_fail("結果が、シグネチャの形と違います(Int ではありません)");
      int64_t i;
      if (!pn_int64_of(v, &i)) pn_fail("結果が Int64 に収まりません");
      pn_lib_put(w, i);
      return;
    }
    case 'L': {
      const char *item = *d;
      *d = pn_shape_skip(item);
      if (pn_kind_of(v) != PN_LIST) pn_fail("結果が、シグネチャの形と違います(リストではありません)");
      pn_lib_put(w, (int64_t)v->n);
      for (uint32_t k = 0; k < v->n; k++) {
        const char *e = item;
        pn_lib_write(&e, pn_list_at(v, k), w);
      }
      return;
    }
    default: {
      uint32_t n = 0;
      while (**d != ';') n = n * 10 + (uint32_t)(*(*d)++ - '0');
      (*d)++;
      if (pn_kind_of(v) != PN_TUPLE || v->n != n) pn_fail("結果が、シグネチャの形と違います(組の成分の数)");
      for (uint32_t k = 0; k < n; k++) pn_lib_write(d, v->f[k], w);
      return;
    }
  }
}
#endif

#endif /* PN_RT_H */
