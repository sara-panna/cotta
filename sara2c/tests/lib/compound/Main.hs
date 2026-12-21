-- Shapes.sara を sara2c --lib にしたものを呼び、値を Haskell の側で計算したものと比べる
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, unless)
import Data.Int (Int64)
import qualified Data.Text as T
import Prelude hiding (sum, reverse)
import qualified Prelude as P
import Shapes hiding (sum)

check :: (Eq a, Show a) => String -> Either SaraError a -> a -> IO ()
check name got want = unless (got == Right want) $ error (name ++ ": " ++ take 200 (show got))

failing :: Show a => String -> Either SaraError a -> IO ()
failing name got = case got of
  Left _  -> pure ()
  Right x -> error (name ++ ": no error, " ++ take 200 (show x))

calls :: Integer -> IO ()
calls n = do
  let lo = toInteger (minBound :: Int64)
      hi = toInteger (maxBound :: Int64)
      big = 2 ^ (64 :: Int) + n
      xs = [1 .. n] ++ [lo, hi, lo - 1, hi + 1, 0, -n, big, -(2 ^ (100 :: Int))]
      ws = [ fromInteger x :: Int64 | x <- [1 .. n] ] ++ [minBound, maxBound]
      ps = [ (x, x + 1) | x <- [1 .. n] ]
  check "swap" (swap (n, -n)) (-n, n)
  check "reverse" (reverse' xs) (P.reverse xs)
  check "reverse, empty" (reverse' []) []
  check "append" (append xs [n]) (xs ++ [n])
  check "add" (add (n, 2)) (n + 2)
  check "dot" (dot ps) (P.sum [ a * b | (a, b) <- ps ])
  check "sums" (sums [[1, 2], [], [n], [big, -big, big]]) [3, 0, n, big]
  check "nest" (nest (1, (n, [4, 5]), 9)) (([4, 5], n + 1), 9)
  check "units" (units (replicate (fromInteger n) ())) (replicate (2 * fromInteger n) ())
  check "three" three [(1, 10), (2, 20), (3, 30)]
  check "squares" (squares [1 .. n]) (map (^ (2 :: Int)) [1 .. n])
  failing "divide by zero half way" (inverses [1, 2, 0, 3])
  check "big squares" (squares [hi, -big]) [hi * hi, big * big]
  check "reverse64" (reverse64 ws) (P.reverse ws)
  check "mixed" (mixed [(maxBound, big), (minBound, -1)]) [(big, maxBound), (-1, minBound)]
  failing "too big while writing" (squares64 [1, 2, 3, hi])
  -- 文字列、文字、二択
  let name = T.pack ("さら" ++ show n ++ "😀")
  check "label" (label n) (n, T.pack "x")
  check "greet" (greet name) (T.concat [T.pack "こんにちは、", name, T.pack "さん"])
  check "greet, empty" (greet T.empty) (T.pack "こんにちは、さん")
  check "bytes" (bytes name) (toInteger (length (show n)) + 6 + 4)
  check "joinAll" (joinAll [name, T.empty, T.pack "abcdefghi"]) (T.concat [name, T.pack "abcdefghi"])
  check "codes" (codes "aあ😀") [97, 12354, 128512]
  check "char? up" (char_q 12354) (Right 'あ')
  check "char? surrogate" (char_q 55296) (Left 55296)
  check "safeDiv" (safeDiv (7 * n, 7)) (Right n)
  check "safeDiv by zero" (safeDiv (n, 0)) (Left (T.pack "0 では割れません"))
  check "lanes" (lanes [Right n, Left (T.pack "あい"), Right big]) (n + 6 + big)
  check "units2" (units2 [Right (), Left (), Right ()]) 2
  -- a call still works after one that failed
  check "after errors" (inverses [1, 2]) [100, 50]
  where reverse' = Shapes.reverse

main :: IO ()
main = do
  forM_ [0 .. 200] calls
  calls 100000
  done <- forM [1 .. 8] $ \t -> do
    v <- newEmptyMVar
    _ <- forkIO (mapM_ (\i -> calls (t + i)) [1 .. 100] >>= evaluate >>= putMVar v)
    pure v
  mapM_ takeMVar done
  leaks <- saraLeaks
  unless (leaks == 0) $ error ("values left alive: " ++ show leaks)
  putStrLn "ok"
