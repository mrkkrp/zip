module Main (main) where

import Lynceus

import Bench.Create qualified as Create
import Bench.Edit qualified as Edit
import Bench.Malformed qualified as Malformed
import Bench.Pure qualified as Pure
import Bench.Read qualified as Read

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ Pure.selector,
      Pure.cp437,
      Pure.unix,
      Create.benchmarks,
      Read.benchmarks,
      Edit.benchmarks,
      Malformed.benchmarks
    ]
