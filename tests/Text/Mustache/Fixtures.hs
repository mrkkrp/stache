{-# LANGUAGE OverloadedStrings #-}

-- | Values that several specs use.
module Text.Mustache.Fixtures
  ( nodes,
  )
where

import Text.Megaparsec (mkPos)

import Text.Mustache.Type

-- | Nodes of every kind.
nodes :: [Node]
nodes =
  [ TextBlock "foo",
    EscapedVar (Key ["foo"]),
    UnescapedVar (Key []),
    Section (Key ["foo"]) [TextBlock "bar"],
    InvertedSection (Key ["foo", "bar"]) [],
    Partial "foo" (Just (mkPos 3)),
    Partial "bar" Nothing
  ]
