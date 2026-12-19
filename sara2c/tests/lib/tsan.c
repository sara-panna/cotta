/* sara2c --lib の並列の試験(lib/run.sh が ThreadSanitizer つきでビルドする)。
   Basic.sara の関数を 8 つのスレッドから同時に呼び、結果とエラーの文面が 1 本のときと同じで、値が残らないこと。
   スタックを継ぎ足す深い再帰(TSan のときは 4096 段ごとに継ぎ足す)と、継ぎ足した上でのスタックあふれも入れる。
   run.sh は継ぎ足しの合計を 8MiB にしてビルドする(あふれは 3 万段ほどで返る) */
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "Basic_sara.h"

enum { THREADS = 8, ROUNDS = 300 };

/* rc は呼び出しの戻り値。r は呼び出しのあとで読む(引数の評価の順は決まっていないので、呼び出しと同じ式では読まない)。
   Int(上限なし)の結果は (r, rn, rl)。rn が 0 なら r そのもの。want_n は期待する桁数(0 なら r = want) */
#define CHECKN(call, want, want_n, want_err) \
  do { \
    int rc_ = (call); \
    if (want_err) bad += !(rc_ == 1 && strcmp(err, (want_err) ? (want_err) : "") == 0); \
    else { bad += !(rc_ == 0 && rn == (want_n) && (rn != 0 || r == (want))); free(rl); rl = nullptr; } \
  } while (0)
#define CHECK(call, want, want_err) CHECKN(call, want, 0, want_err)
#define N(x) (x), 0, nullptr
#define OUT &r, &rn, &rl, err, sizeof err

static void *work(void *arg) {
  long t = (long)arg;
  long bad = 0;
  char err[512];
  /* 2^64 + 1 を Int の引数として渡す(桁は下から 1, 0, 1) */
  static const uint32_t big[3] = { 1, 0, 1 };
  for (int i = 0; i < ROUNDS; i++) {
    int64_t n = (i * 7 + t) % 300, r = 0;
    int32_t rn = 0;
    uint32_t *rl = nullptr;
    CHECK(Basic_loop(N(0), N(n), OUT), 2 * n, nullptr);
    CHECK(Basic_count(N(n), OUT), n, nullptr);
    CHECK(Basic_sumTo(N(n), OUT), n * (n + 1) / 2, nullptr);
    CHECK(Basic_divmod(N(n), N(0), OUT), 0, "0 で割りました");
    CHECKN(Basic_twice(N(INT64_MAX - n), OUT), 0, 2, nullptr); /* 2^64 くらい。2 桁の大きな数 */
    CHECKN(Basic_twice(0, -3, big, OUT), 0, -3, nullptr);       /* -(2^65 + 2)。3 桁の負の数 */
    /* divmod a b = (a / b) * 1000 + (a mod b)。(2^64 + 1) / 2^30 = 2^34、余り 1 */
    CHECK(Basic_divmod(0, 3, big, N(1 << 30), OUT), ((int64_t)1 << 34) * 1000 + 1, nullptr);
    CHECK(Basic_answer(OUT), 42, nullptr);
    if (i % 30 == 0) {
      CHECK(Basic_count(N(10000 + n), OUT), 10000 + n, nullptr);
      CHECK(Basic_count(N(1000000000), OUT), 0, "スタックがあふれました");
    }
  }
  return (void *)bad;
}

int main(void) {
  pthread_t th[THREADS];
  for (long t = 0; t < THREADS; t++) pthread_create(&th[t], nullptr, work, (void *)t);
  long bad = 0;
  for (int t = 0; t < THREADS; t++) {
    void *b;
    pthread_join(th[t], &b);
    bad += (long)b;
  }
  printf("bad=%ld leaks=%llu\n", bad, (unsigned long long)Basic_leaks());
  return 0;
}
