module Main where

import Layoutz
import Control.Concurrent (threadDelay)

files :: [String]
files = ["img-" ++ show i ++ ".png" | i <- [1 .. 80 :: Int]]

resize :: String -> IO ()
resize _ = threadDelay 40000

logLines :: [String]
logLines = ["line " ++ show i | i <- [1 .. 120 :: Int]]

indexLine :: String -> IO ()
indexLine _ = threadDelay 25000

main :: IO ()
main = do
  _ <- loader "Resizing" files resize
  _ <- loaderStream "Tailing" logLines indexLine
  n <- askSpin "Awaking Smaug…" SpinnerDots (threadDelay 1500000 >> pure 42)
  pure ()
