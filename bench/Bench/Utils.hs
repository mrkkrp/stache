{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Helpers shared by the benchmarks.
module Bench.Utils
  ( -- * Inputs
    shapes,
    failures,
    corpus,
    failing,
    template,
    templates,
    keys,
    names,
    pnames,

    -- * Evaluation
    deep,
  )
where

import Control.DeepSeq (NFData)
import Data.Data (Data, gmapQ)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Megaparsec (errorBundlePretty)

import Text.Mustache

-- | Templates of every shape that the parser tells apart, by name.
shapes :: [(String, Text)]
shapes =
  [ ( "text",
      "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed\n\
      \do eiusmod tempor incididunt ut labore et dolore magna aliqua.\n\
      \Ut enim ad minim veniam, quis nostrud exercitation ullamco\n\
      \laboris nisi ut aliquip ex ea commodo consequat.\n"
    ),
    ("escaped variable", "Hello, {{name}}!\n"),
    ("spaced variable", "Hello, {{  name  }}!\n"),
    ("unescaped variable", "Hello, {{&name}}!\n"),
    ("triple mustache", "Hello, {{{name}}}!\n"),
    ("dotted name", "{{person.address.city}}\n"),
    ("implicit iterator", "{{#items}}{{.}}, {{/items}}\n"),
    ("section", "{{#shown}}Shown.{{/shown}}\n"),
    ("inverted section", "{{^shown}}Hidden.{{/shown}}\n"),
    ("nested sections", "{{#a}}{{#b}}{{#c}}Deep.{{/c}}{{/b}}{{/a}}\n"),
    ("dotted section", "{{#a.b.c}}{{d}}{{/a.b.c}}\n"),
    ("implicit section", "{{#.}}{{.}}{{/.}}\n"),
    ( "standalone sections",
      "Begin\n  {{#items}}\n  Item.\n  {{^last}}\n  ,\n  {{/last}}\n\
      \  {{/items}}\nEnd\n"
    ),
    ("comment", "Before {{! a comment }} after.\n"),
    ( "standalone comment",
      "Begin\n  {{! a comment\n  over lines }}\nEnd\n"
    ),
    ("partial", "Before {{> part}} after.\n"),
    ("standalone partial", "Begin\n  {{> part}}\nEnd\n"),
    ("dotted partial", "{{> part.of.it}}\n"),
    ("set delimiters", "{{=<% %>=}}<% name %> and <%={{ }}=%>{{name}}\n"),
    ("standalone set delimiters", "Begin\n  {{=| |=}}\n|name|\nEnd\n"),
    ("braces", "function () { return {a: {b: 1}}; }\n"),
    ("CRLF", "Begin\r\n{{#items}}\r\nItem.\r\n{{/items}}\r\nEnd\r\n"),
    ("empty lines", "\n\n\n\n"),
    ( "comprehensive",
      "It has {{first-thing}} and {{&second-thing}}, as well as a bit of\n\
      \{{third-thing}}.\n\n\
      \John has the following items today:\n\
      \{{#items}}\n  * {{.}}\n{{/items}}\n\
      \{{^items}}\n  None.\n{{/items}}\n\n\
      \{{> lorem-ipsum}}\n"
    )
  ]

-- | Templates that the parser rejects, by name.
failures :: [(String, Text)]
failures =
  [ ("unclosed section", "{{#items}}Item.\n"),
    ("mismatched section", "{{#items}}Item.{{/things}}\n"),
    ("unclosed set delimiters", "{{=<% %>\n"),
    ("unclosed comment", "Before {{! a comment\n"),
    ("missing key", "Hello, {{name.}}!\n"),
    ("missing delimiters", "{{= =}}\n")
  ]

-- | Every shape, repeated.
corpus :: [Text]
corpus = concat (replicate 10 (snd <$> shapes))

-- | Every failure, repeated.
failing :: [Text]
failing = concat (replicate 25 (snd <$> failures))

-- | Compile a template that is known to be valid.
template :: PName -> Text -> Template
template pname s =
  case compileMustacheText pname s of
    Left e -> error (errorBundlePretty e)
    Right x -> x

-- | Every shape, compiled.
templates :: [Template]
templates = [template "shape" s | s <- corpus]

-- | Keys of every kind, repeated.
keys :: [Key]
keys = concat (replicate 100 [Key [], Key ["name"], Key ["a", "b", "c"]])

-- | Names of partials, repeated.
names :: [String]
names = concat (replicate 100 ["part", "lorem-ipsum", "part.of.it"])

-- | 'names' as 'PName's.
pnames :: [PName]
pnames = PName . T.pack <$> names

-- | Evaluate a value to normal form through its 'Data' instance.
deep :: Data a => a -> ()
deep x = x `seq` foldr seq () (gmapQ deep x)

instance NFData Node

instance NFData Template

instance NFData MustacheWarning

instance NFData MustacheException
