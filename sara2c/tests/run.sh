#!/bin/sh
# sara2c の差分テスト。リポジトリのルートで: dune build && sh sara2c/tests/run.sh
#   使うコンパイラは CCS で変えられる(既定は gcc clang)。例: CCS="gcc-14 clang-19 clang-20" sh sara2c/tests/run.sh
#   - 各 tests/*.sara を stage0 のインタプリタで実行した結果と、
#     sara2c で C23 に変換して gcc / clang でビルドした結果を比べる(標準出力・エラー出力・終了コード)。
#   - 正常終了するものは PN_STATS=1 で live=0(メモリを残さない)も確かめる。
#   - lib/ は sara2c --lib の試験(lib/run.sh。ghc があれば Haskell から呼ぶ)。
#   - par/ は sara2c --par の試験(par/run.sh。並列束のレーンをほかのスレッドで動かす)。
#   - errors/*.sara はコンパイルエラーのテスト(下を参照)。コンパイラに依らないので 1 回だけ実行する。
cd "$(dirname "$0")/../.." || exit 2
ISARA=_build/default/stage0/isara.exe
S2C=_build/default/sara2c/sara2c.exe
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
ok=0; bad=0
# core_eval.sara は saralib-std の eval/core_eval.sara の写し。隣に saralib-std があれば(SARALIB で変えられる)、同じかを確かめる。
# 写しは saralib なしでも動くよう、use core.types; の行を core/types.sara の中身に置き換えたもの
SARALIB=${SARALIB:-../saralib-std}
flat_eval() { sed -e '/^use core\.types;$/{r '"$SARALIB/core/types.sara" -e 'd;}' "$SARALIB/eval/core_eval.sara"; }
if [ -f "$SARALIB/eval/core_eval.sara" ]; then
  if flat_eval | cmp -s - sara2c/tests/core_eval.sara; then
    ok=$((ok+1)); echo "ok   [写し] core_eval は saralib-std と同じ"
  else
    bad=$((bad+1)); echo "FAIL [写し] core_eval が saralib-std の eval/core_eval.sara と違います(正本を先に変えて、写します: sh sara2c/tests/copy_core_eval.sh)"
  fi
else
  echo "skip: [写し] saralib-std がありません($SARALIB)"
fi
for cc in ${CCS:-gcc clang}; do
  command -v "$cc" >/dev/null 2>&1 || { echo "skip: $cc がありません"; continue; }
  for f in sara2c/tests/*.sara; do
    name=$(basename "$f" .sara)
    want_out=$("$ISARA" "$f" 2>"$TMP/ie"); want_code=$?; want_err=$(cat "$TMP/ie")
    # 1 行目に (* 出力: … *) があれば、stage0 の出力そのものも確かめる(stage0 と C が同じようにまちがえるのを見逃さない)
    pinned=$(head -1 "$f" | sed -n 's/^(\* 出力: \(.*\) \*)$/\1/p')
    if [ -n "$pinned" ] && [ "$pinned" != "$want_out" ]; then
      echo "FAIL [$cc] $name: stage0 の出力が 1 行目の (* 出力: … *) と違います"
      echo "   期待: $pinned"
      echo "   実際: $want_out"
      bad=$((bad+1)); continue
    fi
    if ! "$S2C" "$f" -o "$TMP/$name.c" 2>"$TMP/ce"; then
      echo "FAIL [$cc] $name: sara2c が失敗: $(cat "$TMP/ce")"; bad=$((bad+1)); continue
    fi
    if ! "$cc" -std=c2x -O2 -Wall -Wextra -pedantic -Werror "$TMP/$name.c" -o "$TMP/$name" 2>"$TMP/cc.err"; then
      echo "FAIL [$cc] $name: C のビルドに失敗"; head -5 "$TMP/cc.err"; bad=$((bad+1)); continue
    fi
    got_out=$(PN_STATS=1 "$TMP/$name" 2>"$TMP/re"); got_code=$?
    got_err=$(grep -v '^allocs=' "$TMP/re")
    stats=$(grep '^allocs=' "$TMP/re")
    good=1
    [ "$got_out" = "$want_out" ] || good=0
    [ "$got_err" = "$want_err" ] || good=0
    [ "$got_code" = "$want_code" ] || good=0
    if [ "$want_code" = 0 ]; then
      case "$stats" in *" live=0") ;; *) good=0 ;; esac
    fi
    if [ $good = 1 ]; then ok=$((ok+1)); echo "ok   [$cc] $name"
    else
      bad=$((bad+1)); echo "FAIL [$cc] $name"
      echo "   期待: out='$want_out' err='$want_err' code=$want_code"
      echo "   実際: out='$got_out' err='$got_err' code=$got_code $stats"
    fi
  done
done
# コンパイルエラーのテスト。errors/*.sara の 1 行目の (* 期待: メッセージ *) が、
# インタプリタ(isara)と変換器(sara2c)のどちらの標準エラー出力とも一致して、終了コードが 1 であること。
# メッセージはそのまま仕様の一部なので、行番号と文面まで一致を見る。
for f in sara2c/tests/errors/*.sara; do
  name=errors/$(basename "$f" .sara)
  want=$(head -1 "$f" | sed -n 's/^(\* 期待: \(.*\) \*)$/\1/p')
  if [ -z "$want" ]; then echo "FAIL $name: 1 行目に (* 期待: … *) がありません"; bad=$((bad+1)); continue; fi
  good=1
  "$ISARA" "$f" >"$TMP/eo" 2>"$TMP/ee"; code=$?
  [ "$code" = 1 ] && [ ! -s "$TMP/eo" ] && [ "$(cat "$TMP/ee")" = "$want" ] || good=0
  "$S2C" "$f" -o "$TMP/e.c" >/dev/null 2>"$TMP/ce"; code2=$?
  [ "$code2" = 1 ] && [ "$(cat "$TMP/ce")" = "$want" ] && [ ! -e "$TMP/e.c" -o ! -s "$TMP/e.c" ] || good=0
  rm -f "$TMP/e.c"
  if [ $good = 1 ]; then ok=$((ok+1)); echo "ok   [compile-error] $name"
  else
    bad=$((bad+1)); echo "FAIL [compile-error] $name"
    echo "   期待: $want"
    echo "   isara:  $(cat "$TMP/ee") (終了コード $code)"
    echo "   sara2c: $(cat "$TMP/ce") (終了コード $code2)"
  fi
done
# 往復のテスト。--core で書き出した Core を、そのまま sara として実行して、元と同じ結果になること
# (Core は sara の一部分)。ROUNDTRIP_SKIP は、まだ通らないもの(stage0/TODO.md)。
# いまは、Core が型の検査を必要とする(シグネチャのない関数は通らない)ことになり、ソースの側の決めごとを待っているもの
ROUNDTRIP_SKIP=""
for f in sara2c/tests/*.sara; do
  name=$(basename "$f" .sara)
  case " $ROUNDTRIP_SKIP " in *" $name "*) continue ;; esac
  "$ISARA" --core "$f" >"$TMP/rt.sara" 2>/dev/null || continue
  want=$("$ISARA" "$f" 2>&1); want_code=$?
  got=$("$ISARA" "$TMP/rt.sara" 2>&1); got_code=$?
  if [ "$got" = "$want" ] && [ "$got_code" = "$want_code" ]; then ok=$((ok+1)); echo "ok   [roundtrip] $name"
  else
    bad=$((bad+1)); echo "FAIL [roundtrip] $name"
    echo "   元:   $want (終了コード $want_code)"
    echo "   Core: $got (終了コード $got_code)"
  fi
done
# 差分のテスト。同じ Core を、core.ml と、その正本 core_eval.sara(saralib-std)の両方で動かして、結果が同じこと。
# isara --core-data が、Core と core.ml の結果を core_eval.sara のデータとして書き出す。
# 結果が関数を含むときと、core_eval.sara がまだ見ていない失敗(あふれ、スタック)は飛ばす。
if [ -f "$SARALIB/eval/core_eval.sara" ]; then
  sed '/^(\* ---- 試し/,$d' "$SARALIB/eval/core_eval.sara" >"$TMP/ev.sara"
  for f in sara2c/tests/*.sara; do
    name=$(basename "$f" .sara)
    "$ISARA" --core-data "$f" >"$TMP/data.sara" 2>/dev/null; code=$?
    if [ "$code" = 3 ]; then echo "skip [差分] $name: 比べられない結果"; continue; fi
    [ "$code" = 0 ] || { bad=$((bad+1)); echo "FAIL [差分] $name: --core-data が失敗"; continue; }
    cat "$TMP/ev.sara" "$TMP/data.sara" >"$TMP/diff.sara"
    got=$(SARALIB=$SARALIB "$ISARA" "$TMP/diff.sara" 2>&1)
    if [ "$got" = 'main = "同じ"' ]; then ok=$((ok+1)); echo "ok   [差分] $name"
    else
      bad=$((bad+1)); echo "FAIL [差分] $name: $got"
      sed 's/^main := .*/main := (got | want);/' "$TMP/data.sara" >"$TMP/data2.sara"
      cat "$TMP/ev.sara" "$TMP/data2.sara" >"$TMP/diff.sara"
      echo "   (core_eval.sara | core.ml): $(SARALIB=$SARALIB "$ISARA" "$TMP/diff.sara" 2>&1)"
    fi
  done
else
  echo "skip: [差分] saralib-std がありません($SARALIB)"
fi
# 検査の差分のテスト。同じ Core とシグネチャを、ccheck.ml と、その正本 core/check.sara(saralib-std)の両方で検査して、
# 結果(通るか、どの定義で何が見つかったか)が同じこと。isara --check-data が、Core と表と ccheck.ml の結果を書き出す。
# 型の検査の前の段で止まるもの(コンパイルエラー)は、検査まで届かないので数えない。
if [ -f "$SARALIB/core/check.sara" ]; then
  # Core の型は core/types.sara 1 つにあり、check.sara と core_eval.sara は use core.types; で読む(さらりの場所は SARALIB)
  sed '/^(\* ---- 試し/,$d' "$SARALIB/core/check.sara" >"$TMP/ck.sara"
  for f in sara2c/tests/*.sara sara2c/tests/errors/*.sara; do
    name=${f#sara2c/tests/}; name=${name%.sara}
    "$ISARA" --check-data "$f" >"$TMP/cdata.sara" 2>/dev/null; code=$?
    [ "$code" = 1 ] && continue
    if [ "$code" = 3 ]; then echo "skip [検査の差分] $name: 比べられない結果"; continue; fi
    cat "$TMP/ck.sara" "$TMP/cdata.sara" >"$TMP/cdiff.sara"
    got=$(SARALIB=$SARALIB "$ISARA" "$TMP/cdiff.sara" 2>&1)
    if [ "$got" = 'main = "同じ"' ]; then ok=$((ok+1)); echo "ok   [検査の差分] $name"
    else
      bad=$((bad+1)); echo "FAIL [検査の差分] $name: $got"
      sed 's/^main := .*/main := (testGot | testWant);/' "$TMP/cdata.sara" >"$TMP/cdata2.sara"
      cat "$TMP/ck.sara" "$TMP/cdata2.sara" >"$TMP/cdiff.sara"
      echo "   (check.sara | ccheck.ml): $(SARALIB=$SARALIB "$ISARA" "$TMP/cdiff.sara" 2>&1)"
    fi
  done
else
  echo "skip: [検査の差分] saralib-std がありません($SARALIB)"
fi
# さらり(saralib)を読むテスト。saralib/lib を SARALIB にして、std/ の直下は use なしで、ほかは use で読まれること。
# saralib/*.sara は、1 行目の (* 出力: … *) と同じ結果になり、C にしても、Core に書き出して読み直しても同じになること。
# saralib/errors/*.sara は、1 行目の (* 期待: … *) のコンパイルエラーになること(名前が _nolib で終わるものは SARALIB なしで)。
FIX=$PWD/sara2c/tests/saralib/lib
for f in sara2c/tests/saralib/*.sara; do
  name=saralib/$(basename "$f" .sara)
  pinned=$(head -1 "$f" | sed -n 's/^(\* 出力: \(.*\) \*)$/\1/p')
  got=$(SARALIB=$FIX "$ISARA" "$f" 2>&1)
  if [ -z "$pinned" ] || [ "$got" != "$pinned" ]; then
    bad=$((bad+1)); echo "FAIL [さらり] $name"; echo "   期待: $pinned"; echo "   実際: $got"; continue
  fi
  ok=$((ok+1)); echo "ok   [さらり] $name"
  SARALIB=$FIX "$ISARA" --core "$f" >"$TMP/srt.sara" 2>&1
  got=$(SARALIB=$FIX "$ISARA" "$TMP/srt.sara" 2>&1)
  if [ "$got" = "$pinned" ]; then ok=$((ok+1)); echo "ok   [さらり roundtrip] $name"
  else bad=$((bad+1)); echo "FAIL [さらり roundtrip] $name: $got"; fi
  for cc in ${CCS:-gcc clang}; do
    command -v "$cc" >/dev/null 2>&1 || continue
    if SARALIB=$FIX "$S2C" "$f" -o "$TMP/s.c" 2>"$TMP/ce" && "$cc" -std=c2x -O2 -Wall -Wextra -pedantic -Werror "$TMP/s.c" -o "$TMP/s" 2>"$TMP/cc.err" \
       && [ "$("$TMP/s" 2>&1)" = "$pinned" ]; then ok=$((ok+1)); echo "ok   [さらり $cc] $name"
    else bad=$((bad+1)); echo "FAIL [さらり $cc] $name: $(cat "$TMP/ce" "$TMP/cc.err" | head -3)"; fi
    # --split: さらりのファイルごとに分けたヘッダーは、1 つだけ読んでも通り、合わせれば同じ結果になる
    rm -rf "$TMP/ssplit"; mkdir "$TMP/ssplit"; alone=""
    SARALIB=$FIX "$S2C" --split -o "$TMP/ssplit/s.c" "$f" 2>"$TMP/ce"
    for h in "$TMP"/ssplit/*.h; do
      printf '#include "%s"\n#include "%s/pn_rt.c"\nint main(void) { return 0; }\n' "$h" "$TMP/ssplit" >"$TMP/h.c"
      "$cc" -std=c2x -fsyntax-only -Wall -Wextra -pedantic -Werror "$TMP/h.c" 2>"$TMP/cc.err" || alone="$alone $(basename "$h")"
    done
    if [ -z "$alone" ] && "$cc" -std=c2x -O2 -Wall -Wextra -pedantic -Werror "$TMP/ssplit/s.c" -o "$TMP/s" 2>"$TMP/cc.err" \
       && [ "$("$TMP/s" 2>&1)" = "$pinned" ]; then ok=$((ok+1)); echo "ok   [さらり --split $cc] $name"
    else bad=$((bad+1)); echo "FAIL [さらり --split $cc] $name:$alone $(cat "$TMP/ce" "$TMP/cc.err" | head -3)"; fi
  done
done
for f in sara2c/tests/saralib/errors/*.sara; do
  name=saralib/errors/$(basename "$f" .sara)
  want=$(head -1 "$f" | sed -n 's/^(\* 期待: \(.*\) \*)$/\1/p')
  case "$name" in *_nolib) lib="" ;; *) lib=$FIX ;; esac
  e1=$(env -u SARALIB ${lib:+SARALIB=$lib} "$ISARA" "$f" 2>&1 >/dev/null); c1=$?
  e2=$(env -u SARALIB ${lib:+SARALIB=$lib} "$S2C" "$f" -o "$TMP/e.c" 2>&1 >/dev/null); c2=$?
  if [ -n "$want" ] && [ "$c1" = 1 ] && [ "$c2" = 1 ] && [ "$e1" = "$want" ] && [ "$e2" = "$want" ]; then
    ok=$((ok+1)); echo "ok   [さらり compile-error] $name"
  else
    bad=$((bad+1)); echo "FAIL [さらり compile-error] $name"; echo "   期待: $want"; echo "   isara: $e1"; echo "   sara2c: $e2"
  fi
done
# 生成した C の見た目のテスト。golden/*.sara を変換して、ランタイム(pn.h と pn_rt.c)のあいだの部分が
# golden/*.c.golden と同じこと(生成器を変えて見た目が変わるときは、差分を読んでから
# UPDATE_GOLDEN=1 sh sara2c/tests/run.sh で書き直す)。動かした結果も stage0 と同じこと。
for f in sara2c/tests/golden/*.sara; do
  name=golden/$(basename "$f" .sara)
  gold=${f%.sara}.c.golden
  if ! "$S2C" "$f" -o "$TMP/g.c" 2>"$TMP/ce"; then
    bad=$((bad+1)); echo "FAIL [見た目] $name: sara2c が失敗: $(cat "$TMP/ce")"; continue
  fi
  sed -n '/^\/\* ==== ここからプログラム/,/^\/\* ==== プログラムはここまで/p' "$TMP/g.c" >"$TMP/g.part"
  if [ -n "${UPDATE_GOLDEN:-}" ]; then cp "$TMP/g.part" "$gold"; fi
  if cmp -s "$TMP/g.part" "$gold"; then ok=$((ok+1)); echo "ok   [見た目] $name"
  else bad=$((bad+1)); echo "FAIL [見た目] $name: 生成した C が $gold と違います"; diff -u "$gold" "$TMP/g.part" | head -20; fi
  # --split: ランタイムは pn.h と pn_rt.c に、読み込んださらりは元のファイルごとのヘッダーに分ける。
  # ランタイムのほかを並べたものが golden/*.split.golden と同じこと(下で、分けたほうもビルドする)
  rm -rf "$TMP/split"; mkdir -p "$TMP/split"
  "$S2C" --split -o "$TMP/split/g.c" "$f"
  sgold=${f%.sara}.split.golden
  for h in "$TMP"/split/*; do case $h in */pn.h|*/pn_rt.c) ;; *) echo "---- $(basename "$h")"; cat "$h" ;; esac; done >"$TMP/split.part"
  if [ -n "${UPDATE_GOLDEN:-}" ]; then cp "$TMP/split.part" "$sgold"; fi
  if cmp -s "$TMP/split.part" "$sgold" && cmp -s "$TMP/split/pn.h" sara2c/pn.h && cmp -s "$TMP/split/pn_rt.c" sara2c/pn_rt.c; then
    ok=$((ok+1)); echo "ok   [見た目 --split] $name"
  else bad=$((bad+1)); echo "FAIL [見た目 --split] $name"; diff -u "$sgold" "$TMP/split.part" | head -20; fi
  want=$("$ISARA" "$f" 2>&1)
  for cc in ${CCS:-gcc clang}; do
    command -v "$cc" >/dev/null 2>&1 || continue
    if "$cc" -std=c2x -O2 -Wall -Wextra -pedantic -Werror "$TMP/split/g.c" -o "$TMP/g" 2>"$TMP/cc.err" && [ "$("$TMP/g" 2>&1)" = "$want" ] \
       && "$cc" -std=c2x -O2 -Wall -Wextra -pedantic -Werror "$TMP/g.c" -o "$TMP/g" 2>"$TMP/cc.err" \
       && [ "$(PN_STATS=1 "$TMP/g" 2>"$TMP/ge")" = "$want" ] && grep -q ' live=0$' "$TMP/ge"; then
      ok=$((ok+1)); echo "ok   [見た目 $cc] $name"
    else bad=$((bad+1)); echo "FAIL [見た目 $cc] $name: $(head -3 "$TMP/cc.err")"; fi
  done
done
# sara2c --lib の試験(Haskell と C から呼ぶ。中身は lib/run.sh)
sh sara2c/tests/lib/run.sh >"$TMP/lib.out" 2>&1
sed '$d' "$TMP/lib.out"
lib_ok=$(tail -1 "$TMP/lib.out" | sed -n 's/^\([0-9]*\) passed, \([0-9]*\) failed$/\1/p')
lib_bad=$(tail -1 "$TMP/lib.out" | sed -n 's/^\([0-9]*\) passed, \([0-9]*\) failed$/\2/p')
if [ -n "$lib_ok" ]; then ok=$((ok+lib_ok)); bad=$((bad+lib_bad))
else bad=$((bad+1)); echo "FAIL [lib] lib/run.sh が最後まで動きませんでした"; tail -1 "$TMP/lib.out"; fi
# sara2c --par の試験(並列束のレーンをほかのスレッドで動かす。中身は par/run.sh)
sh sara2c/tests/par/run.sh >"$TMP/par.out" 2>&1
sed '$d' "$TMP/par.out" | grep -v '^ok ' 
par_ok=$(tail -1 "$TMP/par.out" | sed -n 's/^\([0-9]*\) passed, \([0-9]*\) failed$/\1/p')
par_bad=$(tail -1 "$TMP/par.out" | sed -n 's/^\([0-9]*\) passed, \([0-9]*\) failed$/\2/p')
if [ -n "$par_ok" ]; then ok=$((ok+par_ok)); bad=$((bad+par_bad)); echo "par: $par_ok 通過、$par_bad 失敗"
else bad=$((bad+1)); echo "FAIL [par] par/run.sh が最後まで動きませんでした"; tail -1 "$TMP/par.out"; fi
echo "$ok passed, $bad failed"
[ $bad = 0 ]
