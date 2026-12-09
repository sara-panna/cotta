#!/bin/sh
# sara2typst のテスト。リポジトリのルートで: dune build && sh sara2typst/tests/run.sh
#   - 各 tests/*.sara を変換し、expected/*.typ と比べる(--update で書き換える)
#   - 変換結果を Typst でコンパイルできるか確かめる(uv があるとき)
#   - err_*.sara は構文エラー(終了コード 1、行番号つきのメッセージ)になることを確かめる
cd "$(dirname "$0")/../.." || exit 2
S2T=_build/default/sara2typst/sara2typst.exe
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
update=0; [ "$1" = --update ] && update=1
ok=0; bad=0
for f in sara2typst/tests/*.sara; do
  name=$(basename "$f" .sara)
  case "$name" in
    err_*)
      if "$S2T" "$f" >/dev/null 2>"$TMP/err"; then
        echo "FAIL $name: エラーになるはずが成功した"; bad=$((bad+1))
      elif grep -q "^$f:[0-9]*: 構文エラー: " "$TMP/err"; then
        ok=$((ok+1)); echo "ok   $name (構文エラー)"
      else
        echo "FAIL $name: メッセージが想定と違う: $(cat "$TMP/err")"; bad=$((bad+1))
      fi
      continue ;;
  esac
  if ! "$S2T" "$f" -o "$TMP/$name.typ" 2>"$TMP/err"; then
    echo "FAIL $name: 変換に失敗: $(cat "$TMP/err")"; bad=$((bad+1)); continue
  fi
  exp=sara2typst/tests/expected/$name.typ
  if [ $update = 1 ]; then cp "$TMP/$name.typ" "$exp"; fi
  if ! cmp -s "$TMP/$name.typ" "$exp"; then
    echo "FAIL $name: 期待出力と違う"; diff "$exp" "$TMP/$name.typ" | head -10; bad=$((bad+1)); continue
  fi
  if command -v uv >/dev/null 2>&1; then
    if ! uv run --with typst python -I sara2typst/tests/compile.py "$TMP/$name.typ" "$TMP/$name.pdf" 2>"$TMP/ce"; then
      echo "FAIL $name: Typst でコンパイルできない"; grep -v UV_NATIVE "$TMP/ce" | head -5; bad=$((bad+1)); continue
    fi
  fi
  ok=$((ok+1)); echo "ok   $name"
done
echo "$ok passed, $bad failed"
[ $bad = 0 ]
