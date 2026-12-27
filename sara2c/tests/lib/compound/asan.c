/* sara2c --lib の組とリストの受け渡しを、C から直接呼ぶ(AddressSanitizer と LeakSanitizer つきでビルドする)。
   Haskell の束縛は作らない、形の合わない入力(正しくない UTF-8、Char、二択のレーンも)と、途中で止まる呼び出しで、
   壊れず、何も残らないこと */
#include <stdio.h>
#include <string.h>
#include "Shapes_sara.h"

static int bad;

typedef int (*list_fn)(const int64_t *, size_t, int64_t **, size_t *, char *, size_t);

static void expect(const char *what, list_fn f, const int64_t *in, size_t n, const int64_t *want, size_t want_n) {
  int64_t *out = nullptr;
  size_t len = 0;
  char err[512] = "";
  int rc = f(in, n, &out, &len, err, sizeof err);
  if (want == nullptr) {
    if (rc != 1 || err[0] == '\0' || out != nullptr) bad++, printf("%s: no error\n", what);
  } else if (rc != 0 || len != want_n || memcmp(out, want, want_n * sizeof *want) != 0) {
    bad++, printf("%s: %d %s\n", what, rc, err);
  }
  if (rc == 0) Shapes_free(out);
}

#define COUNT(a) (sizeof(a) / sizeof(a)[0])

int main(void) {
  /* Int64* は、長さのあとに 1 語ずつ */
  static const int64_t list[] = {3, 1, 2, 3}, reversed[] = {3, 3, 2, 1};
  static const int64_t short_[] = {3, 1}, long_[] = {1, 1, 2}, negative[] = {-1}, huge[] = {INT64_MAX};
  /* Int は、桁数のあとに値(桁数 0)か桁。2^64 + 1 は {3, 1, 0, 1} */
  static const int64_t ints[] = {2, 0, 7, 3, 1, 0, 1}, ints_reversed[] = {2, 3, 1, 0, 1, 0, 7};
  static const int64_t minus[] = {1, -3, 1, 0, 1};
  static const int64_t limbs_short[] = {1, 3, 1, 0}, limbs_many[] = {1, INT64_MIN}, limb_negative[] = {1, 1, -1},
                       limb_large[] = {1, 2, 1, INT64_C(4294967296)};
  static const int64_t zero[] = {3, 0, 1, 0, 0, 0, 2}, too_big[] = {3, 0, 1, 0, 2, 0, INT64_MAX};
  static const int64_t nested[] = {2, 2, 0, 1, 0, 2, 0}, summed[] = {2, 0, 3, 0, 0};
  static const int64_t nested_short[] = {2, 2, 0, 1, 0, 2};
  /* Str は、バイト数のあとに 1 語 8 バイトずつ(下のバイトから)。"ab" は {2, 0x6261} */
  static const int64_t strs[] = {3, 2, 0x6261, 0, 9, INT64_C(0x6867666564636261), 0x69},
                       joined[] = {11, INT64_C(0x6665646362616261), INT64_C(0x696867)};
  static const int64_t utf8_bad[] = {1, 1, 0xFF}, utf8_overlong[] = {1, 2, 0x80C0},
                       utf8_surrogate[] = {1, 3, 0xA0EDED}, str_long[] = {1, 100, 0}, str_negative[] = {1, -1};
  /* Char は 1 語。二択は、上なら 1、下なら 2 のあとに中身 */
  static const int64_t chars[] = {2, 97, 0x1F600}, chars_codes[] = {2, 0, 97, 0, 0x1F600};
  static const int64_t char_surrogate[] = {1, 0xD800}, char_negative[] = {1, -1}, char_big[] = {1, 0x110000};
  static const int64_t lanes_in[] = {2, 1, 0, 5, 2, 3, 0x636261}, lanes_out[] = {0, 8};
  static const int64_t lane_bad[] = {1, 3, 0, 5}, lane_short[] = {1, 1, 0};
  for (int i = 0; i < 100; i++) {
    expect("reverse64", Shapes_reverse64, list, COUNT(list), reversed, COUNT(reversed));
    expect("reverse", Shapes_reverse, ints, COUNT(ints), ints_reversed, COUNT(ints_reversed));
    expect("negative big", Shapes_reverse, minus, COUNT(minus), minus, COUNT(minus));
    expect("sums", Shapes_sums, nested, COUNT(nested), summed, COUNT(summed));
    expect("short", Shapes_reverse64, short_, COUNT(short_), nullptr, 0);
    expect("empty input", Shapes_reverse, nullptr, 0, nullptr, 0);
    expect("trailing", Shapes_reverse64, long_, COUNT(long_), nullptr, 0);
    expect("negative length", Shapes_reverse, negative, COUNT(negative), nullptr, 0);
    expect("huge length", Shapes_reverse, huge, COUNT(huge), nullptr, 0);
    expect("limbs, short", Shapes_reverse, limbs_short, COUNT(limbs_short), nullptr, 0);
    expect("limbs, too many", Shapes_reverse, limbs_many, COUNT(limbs_many), nullptr, 0);
    expect("limb, negative", Shapes_reverse, limb_negative, COUNT(limb_negative), nullptr, 0);
    expect("limb, too large", Shapes_reverse, limb_large, COUNT(limb_large), nullptr, 0);
    expect("nested, short", Shapes_sums, nested_short, COUNT(nested_short), nullptr, 0);
    expect("divide by zero", Shapes_inverses, zero, COUNT(zero), nullptr, 0);
    expect("too big while writing", Shapes_squares64, too_big, COUNT(too_big), nullptr, 0);
    expect("joinAll", Shapes_joinAll, strs, COUNT(strs), joined, COUNT(joined));
    expect("utf8, bad byte", Shapes_joinAll, utf8_bad, COUNT(utf8_bad), nullptr, 0);
    expect("utf8, overlong", Shapes_joinAll, utf8_overlong, COUNT(utf8_overlong), nullptr, 0);
    expect("utf8, surrogate", Shapes_joinAll, utf8_surrogate, COUNT(utf8_surrogate), nullptr, 0);
    expect("str, too long", Shapes_joinAll, str_long, COUNT(str_long), nullptr, 0);
    expect("str, negative", Shapes_joinAll, str_negative, COUNT(str_negative), nullptr, 0);
    expect("codes", Shapes_codes, chars, COUNT(chars), chars_codes, COUNT(chars_codes));
    expect("char, surrogate", Shapes_codes, char_surrogate, COUNT(char_surrogate), nullptr, 0);
    expect("char, negative", Shapes_codes, char_negative, COUNT(char_negative), nullptr, 0);
    expect("char, too big", Shapes_codes, char_big, COUNT(char_big), nullptr, 0);
    expect("lanes", Shapes_lanes, lanes_in, COUNT(lanes_in), lanes_out, COUNT(lanes_out));
    expect("lane, bad tag", Shapes_lanes, lane_bad, COUNT(lane_bad), nullptr, 0);
    expect("lane, short", Shapes_lanes, lane_short, COUNT(lane_short), nullptr, 0);
  }
  if (Shapes_leaks() != 0) bad++, printf("values left alive\n");
  printf("bad=%d\n", bad);
  return bad != 0;
}
