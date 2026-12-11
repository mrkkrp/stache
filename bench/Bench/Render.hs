{-# LANGUAGE OverloadedStrings #-}

module Bench.Render (benchmarks) where

import Control.DeepSeq (NFData)
import Data.Aeson
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lynceus

import Bench.Utils
import Text.Mustache
import Text.Mustache.Compile (isMustacheFile)

-- | 'renderMustache' and 'renderMustacheW' on templates and values of
-- every kind that they tell apart.
benchmarks :: Group
benchmarks =
  group
    "render"
    [ rendering "text" [("main", shape "text")] Null,
      rendering "escaped" [("main", "{{v}}\n")] markup,
      rendering "unescaped" [("main", "{{&v}} {{{v}}}\n")] markup,
      rendering
        "scalars"
        [("main", "{{n}} {{f}} {{t}} {{z}}\n")]
        ( object
            [ "n" .= (42 :: Int),
              "f" .= (3.14 :: Double),
              "t" .= True,
              "z" .= Null
            ]
        ),
      renderingW
        "complex values"
        [("main", "{{o}} {{a}} {{&o}} {{{a}}}\n")]
        ( object
            [ "o" .= object ["k" .= ("v" :: Text)],
              "a" .= [1, 2, 3 :: Int]
            ]
        ),
      renderingW
        "missing values"
        [("main", "{{nope}} {{a.b}} {{#c}}{{d}}{{/c}}\n")]
        (object ["a" .= object [], "c" .= True]),
      rendering
        "dotted names"
        [("main", "{{person.name}} lives in {{person.address.city}}.\n")]
        person,
      rendering
        "context precedence"
        [("main", "{{#a}}{{b.c}}{{/a}}\n")]
        ( object
            [ "a" .= object ["b" .= object []],
              "b" .= object ["c" .= ("ERROR" :: Text)]
            ]
        ),
      rendering
        "context stack"
        [("main", "{{#a}}{{#b}}{{#c}}{{x}}{{y}}{{z}}{{/c}}{{/b}}{{/a}}\n")]
        ( object
            [ "a" .= object ["b" .= object ["c" .= z, "y" .= y]],
              "x" .= x
            ]
        ),
      rendering
        "list"
        [("main", "{{#items}}{{name}}: {{price}}\n{{/items}}")]
        ( object
            [ "items"
                .= [ object
                       [ "name" .= ("Item " <> T.pack (show i)),
                         "price" .= i
                       ]
                   | i <- [1 .. 20 :: Int]
                   ]
            ]
        ),
      rendering
        "implicit iterator"
        [("main", shape "implicit iterator")]
        (object ["items" .= [1 .. 50 :: Int]]),
      rendering
        "object section"
        [("main", "{{#person}}{{name}} is {{age}}.{{/person}}\n")]
        person,
      rendering
        "truthy sections"
        [("main", "{{#t}}t{{/t}} {{#s}}s{{/s}} {{#n}}n{{/n}}\n")]
        ( object
            ["t" .= True, "s" .= ("x" :: Text), "n" .= (1 :: Int)]
        ),
      rendering
        "blank sections"
        [ ( "main",
            "{{#z}}z{{/z}}{{#f}}f{{/f}}{{#o}}o{{/o}}{{#a}}a{{/a}}\
            \{{#s}}s{{/s}}\n"
          )
        ]
        blanks,
      rendering
        "inverted sections"
        [ ( "main",
            "{{^z}}z{{/z}}{{^f}}f{{/f}}{{^o}}o{{/o}}{{^a}}a{{/a}}\
            \{{^s}}s{{/s}}{{^t}}t{{/t}}\n"
          )
        ]
        blanks,
      rendering
        "standalone sections"
        [("main", shape "standalone sections")]
        ( object
            [ "items"
                .= [object ["last" .= (i == 10)] | i <- [1 .. 10 :: Int]]
            ]
        ),
      rendering
        "partial"
        [("main", shape "partial"), ("part", "the {{name}} part")]
        (object ["name" .= ("inline" :: Text)]),
      rendering
        "standalone partial"
        [ ("main", shape "standalone partial"),
          ("part", "Line {{v}}\n\nLast {{&v}}\n")
        ]
        (object ["v" .= ("one\ntwo" :: Text)]),
      rendering
        "nested partials"
        [ ("main", "Begin\n  {{> outer}}\nEnd\n"),
          ("outer", "Outer {{v}}\n  {{> inner}}\n"),
          ("inner", "Inner {{v}}\nline\n")
        ]
        (object ["v" .= ("value" :: Text)]),
      rendering
        "missing partial"
        [("main", "Begin\n  {{> nope}}\nEnd {{> nope}}\n")]
        Null,
      rendering "missing template" [] Null,
      bench
        "comprehensive from directory"
        ( withSetup
            (compileMustacheDir "comprehensive" "bench-data")
            (\t -> repeatedly renderMustache t comprehensive)
        ),
      bench
        "partial from directory"
        ( withSetup
            (compileMustacheDir' isMustacheFile "partial" "bench-data")
            (\t -> repeatedly renderMustache t Null)
        )
    ]
  where
    shape name = fromMaybe (error name) (lookup name shapes)
    -- Short, since the instructions that copying text retires depend on
    -- where the copies land.
    markup =
      object ["v" .= ("<a href=\"/tom&jerry\">Tom's & Jerry's</a>" :: Text)]
    person =
      object
        [ "person"
            .= object
              [ "name" .= ("John" :: Text),
                "age" .= (42 :: Int),
                "address" .= object ["city" .= ("Paris" :: Text)]
              ]
        ]
    blanks =
      object
        [ "z" .= Null,
          "f" .= False,
          "o" .= object [],
          "a" .= ([] :: [Int]),
          "s" .= ("" :: Text),
          "t" .= True
        ]
    x = "x" :: Text
    y = "y" :: Text
    z = object ["z" .= ("z" :: Text)]
    comprehensive =
      object
        [ "first-thing" .= ("the first thing" :: Text),
          "second-thing" .= ("the second thing" :: Text),
          "third-thing" .= ("the third thing" :: Text),
          "items" .= [1 .. 10 :: Int]
        ]

-- | Measure 'renderMustache' on a template made of the given ones, the
-- first of which is selected.
rendering :: String -> [(PName, Text)] -> Value -> Bench
rendering name sources =
  bench name . repeatedly renderMustache (compiled sources)

-- | Measure 'renderMustacheW' on a template made of the given ones, the
-- first of which is selected.
renderingW :: String -> [(PName, Text)] -> Value -> Bench
renderingW name sources =
  bench name . repeatedly renderMustacheW (compiled sources)

-- | Render a template with a value repeatedly.
repeatedly ::
  NFData a =>
  (Template -> Value -> a) ->
  Template ->
  Value ->
  Work
repeatedly render t = nf (fmap (render t)) . replicate 100

-- | A template made of the given ones, the first of which is selected, or
-- a template that selects one that is not there.
compiled :: [(PName, Text)] -> Template
compiled [] = Template "main" mempty
compiled sources = foldr1 (<>) (uncurry template <$> sources)
