#!/bin/sh
# sara2c の差分テスト。リポジトリのルートで: dune build && sh sara2c/tests/run.sh
#   使うコンパイラは CCS で変えられる(既定は gcc clang)。例: CCS="gcc-14 clang-19 clang-20" sh sara2c/tests/run.sh
#   - 各 tests/*.pn を stage0 のインタプリタで実行した結果と、
#     sara2c で C23 に変換して gcc / clang でビルドした結果を比べる(標準出力・エラー出力・終了コード)。
#   - 正常終了するものは PN_STATS=1 で live=0(メモリを残さない)も確かめる。
#   - err_stack.pn だけは、インタプリタ側が OCaml のスタックあふれでセグフォルトするので、
#     期待する出力を直接書いてある。
cd "$(dirname "$0")/../.." || exit 2
PN=_build/default/stage0/pn.exe
S2C=_build/default/sara2c/sara2c.exe
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
ok=0; bad=0
for cc in ${CCS:-gcc clang}; do
  command -v "$cc" >/dev/null 2>&1 || { echo "skip: $cc がありません"; continue; }
  for f in sara2c/tests/*.pn; do
    name=$(basename "$f" .pn)
    if [ "$name" = err_stack ]; then
      want_out=""; want_err="実行時エラー: スタックがあふれました"; want_code=1
    else
      want_out=$("$PN" "$f" 2>"$TMP/ie"); want_code=$?; want_err=$(cat "$TMP/ie")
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
echo "$ok passed, $bad failed"
[ $bad = 0 ]
