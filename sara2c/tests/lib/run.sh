#!/bin/sh
# sara2c --lib の試験。リポジトリのルートで: dune build && sh sara2c/tests/lib/run.sh
#   (sara2c/tests/run.sh からも呼ばれる。結果の行は "ok …" か "FAIL …"、最後の行が "N passed, M failed")
#   - lib/<Mod>.sara を sara2c --lib で <Mod>.hs と <Mod>_sara.c にして、
#     lib/<Mod>.calls の 1 行ごとの呼び出し(sara でも Haskell でもそのまま読める形。負の数は (0 - 3) と書く)を、
#     インタプリタ(isara。main := <呼び出し>; を足して実行)と、Haskell から呼んだ結果とで比べる。
#     Haskell の側は isara と同じ形("main = …" か "実行時エラー: …")で書く。
#   - 同じ呼び出しを Haskell の 8 つのスレッドから同時に繰り返しても、結果が変わらず、値が残らない(漏れが 0)こと。
#   - 先頭に export があれば、公開した関数が並べた名前だけ、並べた順であること。lib/errors/*.sara は公開できないもののエラー。
#   - gcc の ThreadSanitizer が使えれば、C から 8 つのスレッドで同時に呼んで、競合がないこと(lib/tsan.c)。
#     スタックを継ぎ足す深さ(呼んだ側のスタックを越える再帰)と、継ぎ足した上でのエラーも入れる。
#   試験では、継ぎ足すスタックの合計(PN_STACK_MAX)を小さくして、あふれのエラーを速く返させる
#   (Haskell は 64MiB。isara が数えきれる深さより十分大きい。TSan は 8MiB)。
#   ghc がなければ Haskell の試験は飛ばす。GHC は GHC、CC は C コンパイラ(既定は gcc)。
cd "$(dirname "$0")/../../.." || exit 2
ISARA=_build/default/stage0/isara.exe
S2C=_build/default/sara2c/sara2c.exe
GHC=${GHC:-ghc}
CC=${CC:-gcc}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
ok=0; bad=0
have_ghc=1
command -v "$GHC" >/dev/null 2>&1 || { have_ghc=0; echo "skip: [lib] $GHC がありません(Haskell の試験を飛ばします)"; }
for f in sara2c/tests/lib/*.sara; do
  m=$(basename "$f" .sara)
  calls=sara2c/tests/lib/$m.calls
  d=$TMP/$m; mkdir -p "$d"
  if ! "$S2C" --lib "$f" -o "$d/$m" 2>"$d/warn"; then
    bad=$((bad+1)); echo "FAIL [lib] $m: sara2c --lib が失敗: $(cat "$d/warn")"; continue
  fi
  # C だけでも、警告なしで通ること
  if "$CC" -std=c2x -O2 -Wall -Wextra -pedantic -Werror -c "$d/${m}_sara.c" -o "$d/c.o" 2>"$d/cc.err"; then
    ok=$((ok+1)); echo "ok   [lib C] $m"
  else
    bad=$((bad+1)); echo "FAIL [lib C] $m"; head -5 "$d/cc.err"; continue
  fi
  # 先頭に export があれば、.h に公開した関数が、並べた名前だけ、並べた順にあること
  want_ex=$(sed -n 's/^export \(.*\);$/\1/p' "$f" | tr -d ' ' | tr ',' '\n')
  if [ -n "$want_ex" ]; then
    got_ex=$(sed -n "s/^int ${m}_\([^(]*\)(.*/\1/p" "$d/${m}_sara.h")
    if [ "$got_ex" = "$want_ex" ]; then ok=$((ok+1)); echo "ok   [lib export] $m"
    else bad=$((bad+1)); echo "FAIL [lib export] $m: 公開した関数 $(echo $got_ex) が、export の $(echo $want_ex) と違います"; fi
  fi
  [ $have_ghc = 1 ] || continue
  # 期待する結果は isara で
  : >"$d/want"
  while IFS= read -r call; do
    [ -n "$call" ] || continue
    # export はファイルの最後の文なので、main はその前に足す
    { grep -v '^export ' "$f"; printf '\nmain := %s;\n' "$call"; grep '^export ' "$f"; } >"$d/one.sara"
    # 結果が Int64 の関数(.hs の型が … -> P.Either SaraError I.Int64)は、isara の答えが 64 ビットに収まらなければ、そのエラーを期待する
    fn=${call%% *}
    if grep -q "^$fn :: .*P.Either SaraError I.Int64\$" "$d/$m.hs"; then w64=1; else w64=0; fi
    "$ISARA" "$d/one.sara" 2>&1 | awk -v w64=$w64 '
      w64 == 1 && /^main = -?[0-9]+$/ {
        n = substr($0, 8); neg = (substr(n, 1, 1) == "-"); if (neg) n = substr(n, 2)
        lim = neg ? "9223372036854775808" : "9223372036854775807"
        if (length(n) > 19 || (length(n) == 19 && n > lim)) { print "実行時エラー: 結果が Int64 に収まりません"; next }
      }
      { print }' >>"$d/want"
  done <"$calls"
  # Haskell の側。-fno-full-laziness と -O0 で、\() -> f 1 2 をスレッドごと、回ごとに、本当に呼び直させる
  {
    echo "import Prelude ()"
    echo "import qualified Prelude as P"
    echo "import Prelude ((-))"
    echo "import qualified Control.Concurrent as C"
    echo "import qualified Control.Exception as X"
    echo "import qualified Control.Monad as M"
    echo "import qualified Data.Int as I"
    echo "import qualified System.IO as IO"
    echo "import $m"
    echo "calls :: [() -> P.String]"
    echo "calls ="
    sep="["
    while IFS= read -r call; do
      [ -n "$call" ] || continue
      echo "  $sep \\() -> fmt ($call)"; sep=","
    done <"$calls"
    echo "  ]"
    cat <<'EOF'
fmt :: P.Show a => P.Either SaraError a -> P.String
fmt (P.Right v) = "main = " P.++ P.show v
fmt (P.Left (SaraError m)) = "実行時エラー: " P.++ m
main :: P.IO ()
main = do
  IO.hSetEncoding IO.stdout IO.utf8
  let want = P.map (\c -> c ()) calls
  M.mapM_ P.putStrLn want
  done <- C.newEmptyMVar
  M.forM_ [1 .. 8 :: P.Int] (\_ -> C.forkIO (do
    bads <- M.forM [1 .. 20 :: P.Int] (\_ ->
      M.forM (P.zip calls want) (\(c, w) -> do
        let g = c ()
        _ <- X.evaluate (P.length g)
        P.return (if g P.== w then 0 else 1 :: P.Int)))
    C.putMVar done (P.sum (P.map P.sum bads))))
  bs <- M.replicateM 8 (C.takeMVar done)
  leaks <- saraLeaks
  IO.hPutStrLn IO.stderr ("parallel_bad=" P.++ P.show (P.sum bs) P.++ " leaks=" P.++ P.show leaks)
EOF
  } >"$d/Main.hs"
  if ! (cd "$d" && "$GHC" -O0 -fno-full-laziness -threaded -v0 -optc-std=c2x -optc-O2 '-optc-DPN_STACK_MAX=((size_t)64<<20)' Main.hs "${m}_sara.c" -o main) >"$d/ghc.err" 2>&1; then
    bad=$((bad+1)); echo "FAIL [lib haskell] $m: ghc が失敗"; head -10 "$d/ghc.err"; continue
  fi
  "$d/main" +RTS -N4 >"$d/got" 2>"$d/stat"; code=$?
  if [ $code = 0 ] && cmp -s "$d/want" "$d/got"; then ok=$((ok+1)); echo "ok   [lib haskell] $m"
  else
    bad=$((bad+1)); echo "FAIL [lib haskell] $m (終了コード $code)"; diff "$d/want" "$d/got" | head -10
  fi
  if [ "$(cat "$d/stat")" = "parallel_bad=0 leaks=0" ]; then ok=$((ok+1)); echo "ok   [lib haskell 並列] $m"
  else bad=$((bad+1)); echo "FAIL [lib haskell 並列] $m: $(cat "$d/stat")"; fi
done
# 公開できないもののコンパイルエラー。lib/errors/*.sara の 1 行目の (* 期待: … *) が、sara2c --lib の標準エラー出力と一致すること
for f in sara2c/tests/lib/errors/*.sara; do
  name=$(basename "$f" .sara)
  want=$(head -1 "$f" | sed -n 's/^(\* 期待: \(.*\) \*)$/\1/p')
  mkdir -p "$TMP/err"
  got=$("$S2C" --lib "$f" -o "$TMP/err/Err" 2>&1 >/dev/null); code=$?
  if [ -n "$want" ] && [ "$code" = 1 ] && [ "$got" = "$want" ]; then ok=$((ok+1)); echo "ok   [lib compile-error] $name"
  else bad=$((bad+1)); echo "FAIL [lib compile-error] $name"; echo "   期待: $want"; echo "   実際: $got (終了コード $code)"; fi
done
# 組とリストの受け渡し(lib/compound)。Haskell から呼んで値を比べ、C からは不正な入力と途中の失敗を AddressSanitizer で
d=$TMP/compound; mkdir -p "$d"
if "$S2C" --lib sara2c/tests/lib/compound/Shapes.sara -o "$d/Shapes" 2>"$d/warn" \
   && "$CC" -std=c2x -O2 -Wall -Wextra -pedantic -Werror -c "$d/Shapes_sara.c" -o "$d/c.o" 2>"$d/cc.err"; then
  ok=$((ok+1)); echo "ok   [lib C] Shapes"
  if "$CC" -std=c2x -O1 -g -fsanitize=address,undefined -fno-sanitize-recover=all -I"$d" "$d/Shapes_sara.c" \
       sara2c/tests/lib/compound/asan.c -o "$d/a" 2>"$d/cc.err"; then
    if "$d/a" >"$d/out" 2>&1 && [ "$(tail -1 "$d/out")" = "bad=0" ]; then ok=$((ok+1)); echo "ok   [lib asan] Shapes"
    else bad=$((bad+1)); echo "FAIL [lib asan] Shapes"; head -20 "$d/out"; fi
  else echo "skip: [lib asan] $CC -fsanitize=address でビルドできません: $(head -1 "$d/cc.err")"; fi
  if [ $have_ghc = 1 ]; then
    cp sara2c/tests/lib/compound/Main.hs "$d/"
    if (cd "$d" && "$GHC" -O1 -threaded -rtsopts -v0 -optc-std=c2x -optc-O2 Main.hs Shapes_sara.c -o main) >"$d/ghc.err" 2>&1 \
       && [ "$("$d/main" +RTS -N4 2>&1)" = ok ]; then ok=$((ok+1)); echo "ok   [lib haskell] Shapes"
    else bad=$((bad+1)); echo "FAIL [lib haskell] Shapes"; head -10 "$d/ghc.err"; fi
  fi
else
  bad=$((bad+1)); echo "FAIL [lib] Shapes: $(cat "$d/warn"; head -5 "$d/cc.err" 2>/dev/null)"
fi
# C から 8 つのスレッドで同時に呼ぶ(ThreadSanitizer)。Basic を使う
d=$TMP/tsan; mkdir -p "$d"
if "$S2C" --lib sara2c/tests/lib/Basic.sara -o "$d/Basic" 2>/dev/null \
   && "$CC" -std=c2x -O1 -g -fsanitize=thread '-DPN_STACK_MAX=((size_t)8<<20)' -I"$d" "$d/Basic_sara.c" sara2c/tests/lib/tsan.c -o "$d/t" 2>"$d/cc.err"; then
  if TSAN_OPTIONS="halt_on_error=1 exitcode=66" "$d/t" >"$d/out" 2>&1 && [ "$(tail -1 "$d/out")" = "bad=0 leaks=0" ]; then
    ok=$((ok+1)); echo "ok   [lib tsan] Basic"
  else bad=$((bad+1)); echo "FAIL [lib tsan] Basic"; tail -20 "$d/out"; fi
else
  echo "skip: [lib tsan] $CC -fsanitize=thread でビルドできません: $(head -1 "$d/cc.err" 2>/dev/null)"
fi
echo "$ok passed, $bad failed"
[ $bad = 0 ]
