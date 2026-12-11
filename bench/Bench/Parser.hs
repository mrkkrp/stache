module Bench.Parser (benchmarks) where

import Data.Text (Text)
import Lynceus
import Text.Megaparsec (errorBundlePretty)

import Bench.Utils
import Text.Mustache.Parser (parseMustache)

-- | 'parseMustache' on templates of every shape and on templates that it
-- rejects.
benchmarks :: Group
benchmarks =
  group "parser" $
    [accepting shape s | (shape, s) <- shapes]
      <> [rejecting reason s | (reason, s) <- failures]

-- | Measure the parser on a template that it accepts.
accepting :: String -> Text -> Bench
accepting name = bench name . nf (fmap run) . replicate 100
  where
    run s =
      case parseMustache "" s of
        Left e -> error (name <> ": " <> errorBundlePretty e)
        Right nodes -> nodes

-- | Measure the parser on a template that it rejects, including the error
-- that it reports.
rejecting :: String -> Text -> Bench
rejecting name = bench name . nf (fmap run) . replicate 100
  where
    run s =
      case parseMustache "" s of
        Left e -> e
        Right _ -> error (name <> ": the parser succeeds")
