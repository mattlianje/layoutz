module Main where

import Layoutz

data Msg = Inc | Dec | Reset

main :: IO ()
main = runApp $ sandbox (0 :: Int) step $ \n ->
  box "counter" [row [button "-" Dec, display n, button "+" Inc]]
    & onScroll (\d -> if d > 0 then Dec else Inc)
    & onClick Reset
  where
    step Inc   = (+ 1)
    step Dec   = subtract 1
    step Reset = const 0
