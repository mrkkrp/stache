{-# LANGUAGE OverloadedStrings #-}

module Bench.Compile (benchmarks) where

import Control.Exception (try)
import Data.List (sort)
import Lynceus
import System.FilePath (takeFileName, (</>))

import Bench.Utils
import Text.Mustache.Compile
import Text.Mustache.Type

-- | Compiling templates from text and from files.
benchmarks :: Group
benchmarks =
  group
    "compile"
    [ bench
        "compileMustacheText"
        (nf (fmap (compileMustacheText "name")) corpus),
      bench
        "compileMustacheText failure"
        (nf (fmap (compileMustacheText "name")) failing),
      bench
        "compileMustacheFile"
        (withSetup files (nfIO . traverse compileMustacheFile)),
      bench
        "compileMustacheFile failure"
        ( nfIO
            ( try (compileMustacheFile "bench/invalid.mustache") ::
                IO (Either MustacheException Template)
            )
        ),
      bench "isMustacheFile" (nf (fmap isMustacheFile) paths)
    ]
  where
    -- The paths are relative and sorted, so that neither the location of
    -- the checkout nor the order of the directory's entries matters.
    files =
      fmap ("bench-data" </>) . sort . fmap takeFileName
        <$> getMustacheFilesInDir "bench-data"
    paths =
      concat . replicate 100 $
        [ "foo.mustache",
          "templates/foo.mustache",
          "foo.mustache.bak",
          "foo",
          ".mustache",
          "foo.txt"
        ]
