/* pn.h -- sara2c が書いた C を読むための言葉の表
 *
 * 生成したプログラムに出てくる pn_… は、全部ここにある(中身は pn_rt.c。動きを知るだけなら、見なくてよい)。
 *
 * 値   pn_val は値へのポインタ。Int、Str、List や、プログラムが決めた型の名前は、どれも pn_val の別名。
 *      読み手のための札で、C は区別しない。
 * 持ち主  値は、持ち主がいるあいだだけ生きている(参照カウント)。約束は 3 つ:
 *      1. 引数が pn_val なら、渡した値は相手のものになる。もう使わない。Int や List と書いた引数も同じ(どれも pn_val)。
 *      2. 引数が pn_ref なら、見せるだけ。渡したあとも自分のもの。
 *      3. あとでも使う値は pn_dup(x) で渡し、使わずに終わる値は pn_drop(x) で手放す。
 *    返ってきた pn_val は自分のもの。返ってきた pn_ref は、もとの値が生きているあいだだけ見てよい。
 *    pn_int(3) のような小さい数、pn_char の文字、文字列の定数(str_…)、大域の値、pn_unit、pn_nil、〜_value は不滅で、手放さなくてよい。
 * 名前  sara の名前のまま。f? は f_q、f' は f_p。コンパイラが付ける名前は、f_out(f の答え)、f_lambda(f の中の、名前のない関数)、
 *      f_value と f_arg1(関数そのものを値にしたもの。下の「関数の値」)、x_init(大域の値 x を作る関数)、str_…(文字列)。
 * マクロ 小文字のマクロは、pn_tuple、pn_list、pn_open、pn_closure、pn_tail と、ファイルの終わりで使う pn_const_str だけ。
 *      どれも、並べた引数の数(か文字列の長さ)を数えて、関数に渡すだけのもの。引数は 1 回ずつ評価する。
 *      並べられるのは 16 個まで(多いときは pn_list_n(数, 配列))。
 *      ほかの小文字の pn_… は、全部ふつうの関数。
 * 調べる gdb で値を見るなら、p *x ではなく call pn_show(stdout, x)(小さい数と文字は、ポインタの中に直接入っている)。
 *
 * sara2c --lib の出力ではさらに pn_call、--par の出力では pn_fork と pn_join を使う(このファイルの終わりに説明がある)。
 */
#ifndef PN_H
#define PN_H

#define _XOPEN_SOURCE 700      /* pn_rt.c が使う(sigaltstack)。ヘッダーを読む前に決めておく */
#include <stddef.h>
#include <stdint.h>

/* 警告を止めるところ: 使わない定義も、止まらない再帰も、sara では正しいプログラム */
#if defined(__GNUC__) || defined(__clang__)
#  pragma GCC diagnostic ignored "-Wunused-function"
#  if defined(__clang__) || __GNUC__ >= 12
#    pragma GCC diagnostic ignored "-Winfinite-recursion"
#  endif
#  ifdef __clang__
#    pragma clang diagnostic ignored "-Wgnu-zero-variadic-macro-arguments" /* pn_closure(f) と、... に何も渡さない */
#    pragma clang diagnostic ignored "-Wundefined-internal" /* このヘッダーだけを読んだとき(エディターなど)。中身は pn_rt.c */
#  endif
#endif

typedef struct pn_obj pn_obj;
typedef pn_obj *pn_val;        /* 値。引数なら、受け取った側のものになる */
typedef const pn_obj *pn_ref;  /* 見せてもらうだけの値。手放さない */

typedef pn_val Int, Char, Str; /* 数、文字、文字列 */
typedef pn_val Byte, Int8, Int16, Int32, Int64, UInt8, UInt16, UInt32, UInt64, Float; /* 幅の決まった数 */
typedef pn_val List;           /* リスト <a, b, c> */
typedef pn_val Bundle, Unit;   /* 束 (a | b | c) と、中身のない束 () */
typedef pn_val Fun;            /* 関数の値 */
typedef pn_val 二択;           /* Up か Down のどちらか(下の「構成子」) */

/* ---- 値を作る。中身に渡した値は、作ったもののものになる ---- */

static pn_val pn_int(int64_t i);                  /* 数。sara の Int に上限はない(大きくなれば、箱に入る) */
static pn_val pn_char(int64_t c);                 /* 文字: pn_char(U'あ') */
static pn_val pn_unit;                            /* ()。中身のない束 */
static pn_val pn_nil;                             /* <>。空のリスト */
#define pn_tuple(...) pn_tuple_n(PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))   /* 束 (a | b): pn_tuple(a, b) */
#define pn_list(...)  pn_list_n(PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))    /* リスト <a, b>: pn_list(a, b) */
static pn_val pn_cons(pn_val head, pn_val tail);  /* tail の先頭に head を足したリスト */
static pn_val pn_new(uint16_t ctor, pn_val x);    /* 構成子の札を付ける: pn_new(Order_Cash, items)。中身がなければ x は pn_unit */

/* 構成子。いくつかの形のどれか 1 つ、という値に付ける札。
   enum { Order_Cash = PN_CTOR(3), Order_Card, … } は、3 番目の型の、1 つ目、2 つ目 … の構成子の番号 */
#define PN_CTOR(type) ((type) << 8 | 1)

/* どの型より先に決めてある二択。Up は「成り立つ、うまくいった」、Down は「そうでない」(sara では 上 と 下 とも書く)。
   失敗するかもしれない関数は、pn_new(Up, 答え) か pn_new(Down, わけ) を返す */
enum : uint16_t { Up = PN_CTOR(1), Down };

/* ---- 持ち主を増やす、減らす ---- */

static pn_val pn_dup(pn_ref x);                   /* x をもう 1 回使う。写しは作らない(持ち主を 1 人ふやして、同じ x を返す) */
static void pn_drop(pn_val x);                    /* x をもう使わない。持ち主がいなくなったら片づける */

/* ---- 見るだけ ---- */

static uint16_t pn_tag(pn_ref x);                 /* x を作った構成子の番号: switch (pn_tag(x)) { case Order_Cash: … } */
static bool pn_is(pn_ref x, uint16_t ctor);       /* x は、その構成子で作ったか */
static bool pn_eq(pn_ref a, pn_ref b);            /* a = b(中身どうしを比べる) */
static bool pn_lt(pn_ref a, pn_ref b);            /* a < b(Int か Str) */
static bool pn_list_nonempty(pn_ref xs);
static bool pn_str_nonempty(pn_ref s);
static pn_ref pn_payload(pn_ref x);               /* 構成子の中身を見る */

/* 名前の終わりが _drop なら、見てから手放す(渡したものは、もう使わない) */
static uint16_t pn_tag_drop(pn_val x);
static bool pn_eq_drop(pn_val a, pn_val b);
static bool pn_lt_drop(pn_val a, pn_val b);

/* ---- 開ける、分ける。渡したものは手放し、中身を自分のものにする ---- */

static pn_val pn_unwrap(pn_val x);                /* 構成子の中身 */
static pn_val pn_unwrap_as(pn_val x, uint16_t ctor); /* 同じ。構成子が ctor でなければ止まる */
/* 束 t を開いて、成分を順に入れる: pn_open(t, &a, &b)。いらない成分は nullptr と書く(捨てられる) */
#define pn_open(t, ...) \
  pn_open_n(t, PN_COUNT(__VA_ARGS__), (pn_val *[PN_COUNT(__VA_ARGS__) + 1]){ __VA_ARGS__ })
static pn_val pn_proj(pn_val t, uint32_t i);      /* 束 t の i 番目の成分(1 から) */
static void pn_uncons(pn_val xs, pn_val *head, pn_val *tail); /* 空でないリストを、先頭と残りに。先頭がいらなければ nullptr */
static pn_val pn_uncons_pair(pn_val xs);          /* 同じものを、束 (先頭 | 残り) で */
static pn_val pn_uncons_scalar(pn_val s);         /* 空でない Str を、束 (先頭の Char | 残りの Str) に */

/* ---- 計算。どちらの引数も渡しきり。できないとき(0 で割るなど)は、エラーを書いて止まる ---- */

static pn_val pn_add(pn_val a, pn_val b);
static pn_val pn_sub(pn_val a, pn_val b);
static pn_val pn_mul(pn_val a, pn_val b);
static pn_val pn_div(pn_val a, pn_val b);         /* 余りが 0 以上になる割り算 */
static pn_val pn_mod(pn_val a, pn_val b);
static pn_val pn_concat(pn_val strs);             /* Str のリストを、1 つの Str に */
static pn_val pn_lenBytes(pn_val s);
static pn_val pn_toStr(pn_val c);                 /* Char を 1 字の Str に */
static pn_val pn_codePoint(pn_val c);             /* Char の番号 */
static pn_val pn_from_code_point(pn_val n);       /* 番号の Char。なければ nullptr */
static pn_val pn_slice_span(pn_val s, pn_val span); /* s の [start, end) バイト。切れない所なら nullptr */

/* ---- 関数の値 ----
   sara の定義は、そのまま C の関数で、f(a, b) と呼ぶ。map に渡すときのように、関数そのものを値にするなら:
     size_value               size の値(静的な pn_obj。&size_value で渡す)
     size_arg1(self, x)       size の値に、1 つ目の引数を渡したときに動く関数。size_arg2 は、2 つ目を渡したとき
     pn_closure(f, a, b)      a と b を持たせた、関数の値。f(self, x) の中では、pn_take(self, 0) が a、pn_take(self, 1) が b */

typedef pn_val pn_bounce;                         /* 答えか、「次はこれを呼んで」という印。下の「末尾の呼び出し」 */
typedef pn_bounce (*pn_fn)(pn_obj *self, pn_val arg); /* self は借りているだけ(手放さない)。arg はもらう */
#define pn_closure(fn, ...) pn_closure_n(fn, PN_COUNT(__VA_ARGS__), PN_CAPS(__VA_ARGS__))
#define PN_FUN_VALUE(f) { .rc = PN_IMMORTAL, .kind = PN_FUN, .cls = PN_POOL_NONE, .u = { .fn = f } }
static pn_val pn_take(pn_obj *self, uint32_t i);  /* self に持たせた i 番目の値(0 から)をもらう。同じ i は 1 度だけ */
static pn_val pn_apply(pn_val f, pn_val x);       /* 関数の値 f に x を渡して、答えを待つ */

/* ---- 末尾の呼び出し ----
   結果が pn_bounce の関数は、答えの代わりに「次はこれを呼んで」という印を返すことがある(C のスタックを積まないため)。
   印を作るのが pn_tail と pn_tailcall(作られた印を、そのまま return する関数もある)、印がなくなるまで呼び続けて答えにするのが pn_run。pn_apply は、自分でそうする。
   印は、すぐ return するか pn_run に渡す(次に渡す値は、決まった置き場に 1 組だけ置いてあるので)。
   C にとっては pn_bounce も pn_val も同じ型なので、pn_run を忘れても、コンパイラは教えてくれない */

#define pn_tail(f, ...) pn_tail_to((pn_anyfn)(f), PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__)) /* 次は f(a, b)。引数は 8 つまで */
static pn_bounce pn_tailcall(pn_val f, pn_val x); /* 次は pn_apply(f, x) */
static pn_val pn_run(pn_bounce r);

/* ---- 止まる ---- */

[[noreturn]] static void pn_fail(const char *msg);
static void pn_one_arm(int holds);                /* 条件の腕が 2 つ以上成り立っていたら止まる */

/* ---- 裏方(ファイルの終わりの方でだけ使う) ---- */

static pn_val pn_const_str_n(const char *s, size_t len); /* 不滅の文字列。pn_const_str("赤") と書く(文字列リテラルだけ) */
#define pn_const_str(s) pn_const_str_n("" s "", sizeof(s) - 1)
static pn_val pn_const_int(int64_t i);            /* 即値に入らない大きさの、不滅の数 */
static pn_val pn_const_big(const char *digits);   /* int64_t にも入らない、不滅の数 */
static pn_val pn_keep(pn_val x);                  /* x を中身ごと不滅にする(大域の値) */
static void pn_init(const char *(*ctor_name)(uint16_t ctor)); /* 構成子の番号から名前を引く関数を渡す(表示に使う。なければ nullptr) */
static void pn_print_main(pn_val x);              /* main = (Up 3 | <"a", "b">) のように書いて、手放す */
static int pn_finish(void);                       /* 後片づけ。main の終了コードを返す */

/* ---- ここから下は、上のマクロと、静的な値を書くためのもの。読むときは飛ばしてよい ---- */

/* 並べた引数の数(0 〜 16)と、それを配列にしたもの。これより多いときは、pn_list_n(数, 配列) と書く */
#define PN_COUNT_(_1, _2, _3, _4, _5, _6, _7, _8, _9, _10, _11, _12, _13, _14, _15, _16, n, ...) n
#define PN_COUNT(...) \
  PN_COUNT_(__VA_ARGS__ __VA_OPT__(,) 16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0, 0)
#define PN_ARGS(...) (pn_val[]){ __VA_ARGS__ }
#define PN_CAPS(...) (pn_val[PN_COUNT(__VA_ARGS__) + 1]){ __VA_ARGS__ }  /* 0 個でもよい */

typedef void (*pn_anyfn)(void);
enum : uint32_t { PN_MAX_ARGS = 8 };               /* C の関数にする引数の数の上限 */
static pn_val pn_tuple_n(uint32_t n, pn_val *xs);
static pn_val pn_list_n(uint32_t n, pn_val *xs);
static void pn_open_n(pn_val t, uint32_t n, pn_val *const *out);
static pn_val pn_closure_n(pn_fn fn, uint32_t n, pn_val *caps);
static pn_bounce pn_tail_to(pn_anyfn fn, uint32_t n, const pn_val *args);

/* 値の中身 */
enum : uint32_t { PN_IMMORTAL = UINT32_MAX }; /* 不滅の値の rc */
enum : uint8_t { PN_POOL_SLOTS = 4, PN_POOL_NONE = UINT8_MAX }; /* 大きさの組の番号 cls */
/* () は 0 個の組(PN_TUPLE で n = 0)。「ない」専用の種類は持たない */
/* リストは、共有できる配列 PN_BUF の一部を指す見方 PN_LIST(pn_rt.c の「リスト」) */
/* PN_TASK は並列束のレーン(PN_PAR のときだけ作る。値としては見えない) */
enum pn_kind : uint8_t { PN_INT, PN_STR, PN_TUPLE, PN_INJECT, PN_FUN, PN_LIST, PN_BUF, PN_CHAR, PN_TASK };

struct pn_obj {
  uint32_t rc;
  enum pn_kind kind;
  uint8_t tag;   /* PN_INJECT: タグ(その和の中の位置) */
  uint8_t sum;   /* PN_INJECT: 和の番号。構成子の正体は(和の番号, タグ)。分岐でも確かめる */
  uint8_t cls;   /* 確保の大きさの組(pn_rt.c の「置き場」)。PN_POOL_NONE なら malloc / free だけ */
  uint32_t n;    /* PN_TUPLE / PN_INJECT / PN_FUN: f の個数。PN_STR: バイト数。PN_LIST: 長さ。PN_BUF: 容量 */
  union {
    int64_t i;   /* PN_INT。PN_CHAR: Unicode のスカラ値。PN_LIST: 配列の中の始まり。PN_BUF: 持っている要素の始まり(lo) */
    pn_fn fn;    /* PN_FUN */
    pn_obj *next; /* 置き場で、次の空き */
  } u;
  pn_val f[];    /* PN_STR では UTF-8 のバイト列(NUL 終端)として使う */
};

#ifdef PN_LIB  /* ライブラリ(sara2c --lib)でだけ使う */
/* 定義 f の呼び出し f(a, b)。呼ぶ前にスタックの残りを見て、足りなければ継ぎ足す */
static pn_val pn_call_n(pn_anyfn fn, uint32_t n, const pn_val *args);
#define pn_call(f, ...) pn_call_n((pn_anyfn)(f), PN_COUNT(__VA_ARGS__), PN_ARGS(__VA_ARGS__))
#endif
#ifdef PN_PAR  /* レーンを並べて動かすプログラム(sara2c --par)でだけ使う */
typedef struct pn_lane pn_lane;                   /* レーンの置き場。呼ぶ関数のスタックに置く */
/* まだ渡していないレーン。作ったスレッドのスタックの上にあり、関数と捕まえた値を持つだけ(確保しない)。
   渡すときに初めて、クロージャとレーンの値(PN_TASK)を作る */
#define PN_LANE_CAPS 8
struct pn_lane {
  pn_fn fn;
  uint32_t nc;
  pn_val caps[PN_LANE_CAPS];
  pn_val clo;      /* 捕まえた値が PN_LANE_CAPS より多いときだけ、先に作ったクロージャ */
  pn_val task;     /* 渡したあとのレーンの値(自分の参照)。渡していなければ nullptr */
  pn_lane *prev, *next;
};
/* fn をレーンにする(手の空いたスレッドが先に動かすかもしれない)。a と b の持ち方は pn_closure(fn, a, b) と同じ */
static pn_val pn_fork_n(pn_lane *l, pn_fn fn, uint32_t nc, pn_val *caps);
#define pn_fork(lane, fn, ...) pn_fork_n(lane, fn, PN_COUNT(__VA_ARGS__), PN_CAPS(__VA_ARGS__))
static pn_val pn_join(pn_val lane);               /* レーンの答えを待つ。まだだれも動かしていなければ、ここで動かす */
#endif

#endif /* PN_H */
