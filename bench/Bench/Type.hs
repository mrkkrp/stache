{-# LANGUAGE OverloadedStrings #-}

module Bench.Type (benchmarks) where

import Control.DeepSeq (rnf)
import Control.Exception (Exception (..))
import Data.Aeson (object, (.=))
import Data.String (fromString)
import Data.Text (Text)
import Lynceus

import Bench.Utils
import Text.Mustache
import Text.Mustache.Type (showKey)

-- | The instances and the helpers of "Text.Mustache.Type".
benchmarks :: Group
benchmarks =
  group
    "type"
    [ bench "Eq" (nf (uncurry (zipWith (==))) (templates, templates')),
      bench "Ord" (nf (fmap (uncurry compare)) pairs),
      bench "Show" (nf (fmap show) templates),
      bench "Semigroup" (nf (fmap (foldr1 (<>))) (replicate 100 named)),
      bench "IsString" (nf (fmap (unPName . fromString)) names),
      bench "NFData Key" (whnf rnf keys),
      bench "NFData PName" (whnf rnf pnames),
      bench "Exception" (nf (fmap displayException) exceptions),
      bench "showKey" (nf (fmap showKey) keys),
      bench
        "displayMustacheWarning"
        (nf (fmap displayMustacheWarning) warnings)
    ]
  where
    templates' = [template "shape" s | s <- corpus]
    pairs = [(x, y) | x <- shapeTemplates, y <- shapeTemplates]
    shapeTemplates = template "shape" . snd <$> shapes
    named = [template (fromString shape) s | (shape, s) <- shapes]
    exceptions =
      [ MustacheParserException e
      | Left e <- compileMustacheText "" <$> failing
      ]
    warnings =
      concat . replicate 100 . fst $
        renderMustacheW
          (template "main" "{{nope}} {{a.b}} {{o}} {{.}}")
          (object ["a" .= object [], "o" .= object ["k" .= ("v" :: Text)]])
