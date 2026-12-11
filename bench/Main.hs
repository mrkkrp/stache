module Main (main) where

import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Lynceus

import Bench.Compile qualified as Compile
import Bench.Parser qualified as Parser
import Bench.Render qualified as Render
import Bench.TH qualified as TH
import Bench.Type qualified as Type

main :: IO ()
main = do
  -- Files are read in the locale's encoding, whose decoder would otherwise
  -- change what reading them costs from one machine to another.
  setLocaleEncoding utf8
  defaultMain
    "bench/bench.record"
    [ Parser.benchmarks,
      Render.benchmarks,
      Compile.benchmarks,
      TH.benchmarks,
      Type.benchmarks
    ]
