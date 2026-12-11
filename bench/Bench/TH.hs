{-# LANGUAGE OverloadedStrings #-}

module Bench.TH (benchmarks) where

import Data.Data (Data)
import Data.Text qualified as T
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax qualified as TH
import Lynceus

import Bench.Utils
import Text.Mustache
import Text.Mustache.Compile.TH qualified as TH

-- | The quasi-quoter, the compilation of text at compile time, and the
-- instances of 'TH.Lift', run as the compiler runs them.
benchmarks :: Group
benchmarks =
  group
    "th"
    [ quoting "mustache" (quoteExp TH.mustache . T.unpack) shapeTexts,
      quoting
        "compileMustacheText"
        (TH.compileMustacheText "name")
        shapeTexts,
      lifting "Template" templates,
      lifting "Node" nodes,
      lifting "Key" keys,
      lifting "PName" pnames,
      liftingTyped "Template" templates,
      liftingTyped "Node" nodes,
      liftingTyped "Key" keys,
      liftingTyped "PName" pnames
    ]
  where
    shapeTexts = snd <$> shapes
    nodes = concatMap (concat . templateCache) templates

-- | Measure a quotation on the inputs with the syntax trees that it
-- builds.
quoting :: Data a => String -> (b -> TH.Q a) -> [b] -> Bench
quoting name f = bench name . nfIO . traverse (fmap deep . TH.runQ . f)

-- | Measure lifting the values with the syntax trees that it builds.
lifting :: TH.Lift a => String -> [a] -> Bench
lifting name =
  bench (name <> " lift") . nfIO . traverse (fmap deep . TH.lift)

-- | Measure lifting the values to typed expressions with the syntax trees
-- that it builds.
liftingTyped :: TH.Lift a => String -> [a] -> Bench
liftingTyped name =
  bench (name <> " liftTyped")
    . nfIO
    . traverse (fmap (deep . TH.unType) . TH.examineCode . TH.liftTyped)
