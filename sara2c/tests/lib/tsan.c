/* sara2c --lib の並列の試験(lib/run.sh が ThreadSanitizer つきでビルドする)。
   Basic.sara の関数を 8 つのスレッドから同時に呼び、結果とエラーの文面が 1 本のときと同じで、値が残らないこと。
   スタックを継ぎ足す深い再帰(TSan のときは 4096 段ごとに継ぎ足す)と、継ぎ足した上でのスタックあふれも入れる。
   run.sh は継ぎ足しの合計を 8MiB にしてビルドする(あふれは 3 万段ほどで返る) */
#include <pthread.h>
#include <stdio.h>
#include <string.h>
#include "Basic_sara.h"

enum { THREADS = 8, ROUNDS = 300 };

/* rc は呼び出しの戻り値。r は呼び出しのあとで読む(引数の評価の順は決まっていないので、呼び出しと同じ式では読まない) */
#define CHECK(call, want, want_err) \
  do { \
    int rc_ = (call); \
    bad += (want_err) ? !(rc_ == 1 && strcmp(err, (want_err) ? (want_err) : "") == 0) : !(rc_ == 0 && r == (want)); \
  } while (0)

static void *work(void *arg) {
  long t = (long)arg;
  long bad = 0;
  char err[512];
  for (int i = 0; i < ROUNDS; i++) {
    int64_t n = (i * 7 + t) % 300, r = 0;
    CHECK(Basic_loop(0, n, &r, err, sizeof err), 2 * n, nullptr);
    CHECK(Basic_count(n, &r, err, sizeof err), n, nullptr);
    CHECK(Basic_sumTo(n, &r, err, sizeof err), n * (n + 1) / 2, nullptr);
    CHECK(Basic_divmod(n, 0, &r, err, sizeof err), 0, "0 で割りました");
    CHECK(Basic_twice(INT64_MAX - n, &r, err, sizeof err), 0, "結果の Int が 64 ビットに収まりません");
    CHECK(Basic_answer(&r, err, sizeof err), 42, nullptr);
    if (i % 30 == 0) {
      CHECK(Basic_count(10000 + n, &r, err, sizeof err), 10000 + n, nullptr);
      CHECK(Basic_count(1000000000, &r, err, sizeof err), 0, "スタックがあふれました");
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
