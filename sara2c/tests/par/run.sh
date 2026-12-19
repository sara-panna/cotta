#!/bin/sh
# sara2c --par の試験。リポジトリのルートで: dune build && sh sara2c/tests/par/run.sh
#   par/*.sara と、sara2c/tests/*.sara の全部を --par で C にして、stage0 のインタプリタと同じ結果
#   (標準出力・標準エラー出力・終了コード)になることを確かめる。正常に終わるものは live=0 も見る。
#   スレッドを 4 つにし、PN_PAR_GAP=0(手の空いたスレッドがいれば、レーンを作るたびに渡す)で、できるだけ多くのレーンをほかのスレッドで動かす。
#   各プログラムを PAR_RUNS 回(既定 3)動かす(スレッドの順番で答えが変わらないこと)。
#   gcc の ThreadSanitizer が使えれば、par/*.sara のエラーにならないものを TSan でも動かす。
cd "$(dirname "$0")/../../.." || exit 2
ISARA=_build/default/stage0/isara.exe
S2C=_build/default/sara2c/sara2c.exe
CC=${CC:-gcc}
RUNS=${PAR_RUNS:-3}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
ok=0; bad=0
for f in sara2c/tests/par/*.sara sara2c/tests/*.sara; do
  name=par/$(basename "$f" .sara)
  case "$f" in sara2c/tests/par/*) ;; *) name="par-corpus/$(basename "$f" .sara)" ;; esac
  want_out=$("$ISARA" "$f" 2>"$TMP/ie"); want_code=$?; want_err=$(cat "$TMP/ie")
  pinned=$(head -1 "$f" | sed -n 's/^(\* 出力: \(.*\) \*)$/\1/p')
  if [ -n "$pinned" ] && [ "$pinned" != "$want_out" ]; then
    bad=$((bad+1)); echo "FAIL $name: stage0 の出力が 1 行目の (* 出力: … *) と違います"; continue
  fi
  if ! "$S2C" --par "$f" -o "$TMP/p.c" 2>"$TMP/ce"; then
    bad=$((bad+1)); echo "FAIL $name: sara2c --par が失敗: $(cat "$TMP/ce")"; continue
  fi
  if ! "$CC" -std=c2x -O2 -pthread -Wall -Wextra -pedantic -Werror "$TMP/p.c" -o "$TMP/p" 2>"$TMP/cc.err"; then
    bad=$((bad+1)); echo "FAIL $name: C のビルドに失敗"; head -5 "$TMP/cc.err"; continue
  fi
  good=1; i=0
  while [ $i -lt "$RUNS" ]; do
    i=$((i+1))
    got_out=$(PN_THREADS=4 PN_PAR_GAP=0 PN_STATS=1 "$TMP/p" 2>"$TMP/re"); got_code=$?
    got_err=$(grep -v '^allocs=' "$TMP/re")
    stats=$(grep '^allocs=' "$TMP/re")
    [ "$got_out" = "$want_out" ] && [ "$got_err" = "$want_err" ] && [ "$got_code" = "$want_code" ] || good=0
    if [ "$want_code" = 0 ]; then case "$stats" in *" live=0") ;; *) good=0 ;; esac; fi
    [ $good = 1 ] || break
  done
  if [ $good = 1 ]; then ok=$((ok+1)); echo "ok   $name"
  else
    bad=$((bad+1)); echo "FAIL $name ($i 回目)"
    echo "   期待: out='$want_out' err='$want_err' code=$want_code"
    echo "   実際: out='$got_out' err='$got_err' code=$got_code $stats"
  fi
done
# ThreadSanitizer(参照カウントと待ち行列の競合を見る)
if echo 'int main(void){return 0;}' > "$TMP/t.c" && "$CC" -fsanitize=thread "$TMP/t.c" -o "$TMP/t" 2>/dev/null && "$TMP/t" 2>/dev/null; then
  for f in sara2c/tests/par/*.sara; do
    name=par-tsan/$(basename "$f" .sara)
    case "$(basename "$f")" in err_*) continue ;; esac
    want_out=$("$ISARA" "$f" 2>/dev/null)
    "$S2C" --par "$f" -o "$TMP/p.c" 2>/dev/null && "$CC" -std=c2x -O1 -g -pthread -fsanitize=thread "$TMP/p.c" -o "$TMP/pt" 2>"$TMP/cc.err" || {
      bad=$((bad+1)); echo "FAIL $name: ビルドに失敗"; head -3 "$TMP/cc.err"; continue; }
    got_out=$(PN_THREADS=4 PN_PAR_GAP=0 TSAN_OPTIONS=halt_on_error=1 "$TMP/pt" 2>"$TMP/te"); code=$?
    if [ "$got_out" = "$want_out" ] && [ $code = 0 ] && ! grep -q "WARNING: ThreadSanitizer" "$TMP/te"; then ok=$((ok+1)); echo "ok   $name"
    else bad=$((bad+1)); echo "FAIL $name"; head -30 "$TMP/te"; fi
  done
else
  echo "skip: ThreadSanitizer が使えません"
fi
echo "$ok passed, $bad failed"
[ $bad = 0 ]
