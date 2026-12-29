# Stache

[![License BSD3](https://img.shields.io/badge/license-BSD3-brightgreen.svg)](https://opensource.org/licenses/BSD-3-Clause)
[![Hackage](https://img.shields.io/hackage/v/stache.svg?style=flat)](https://hackage.haskell.org/package/stache)
[![Stackage Nightly](https://www.stackage.org/package/stache/badge/nightly)](https://www.stackage.org/nightly/package/stache)
[![Stackage LTS](https://www.stackage.org/package/stache/badge/lts)](https://www.stackage.org/lts/package/stache)

This is a Haskell implementation of Mustache templates. The implementation
conforms to version 1.1.3 of the official [Mustache
specification](https://github.com/mustache/spec). It has a minimal but
complete API—three functions to compile templates (from a directory, from a
file, and from lazy text) and one to render them.

The implementation uses the Megaparsec parsing library to parse the
templates, which results in high-quality error messages.

For rendering one only needs to create an Aeson `Value` that is used for
interpolation of template variables. Since the library re-uses Aeson's
instances and most data types in the Haskell ecosystem are instances of
classes like `Data.Aeson.ToJSON`, the process is simple for the end user.

Template Haskell helpers for compilation of templates at compile time are
available in the `Text.Mustache.Compile.TH` module.

One feature that is not currently supported is lambdas. The feature is
marked as optional in the spec and can be emulated via processing of the
parsed template representation. The decision to drop lambdas is intentional,
for
the sake of simplicity and better integration with Aeson.

## Usage

Here is an example of basic usage:

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Aeson
import Data.Text
import Text.Megaparsec
import Text.Mustache
import qualified Data.Text.Lazy.IO as TIO

main :: IO ()
main = do
  let res = compileMustacheText "foo"
        "Hi, {{name}}! You have:\n{{#things}}\n  * {{.}}\n{{/things}}\n"
  case res of
    Left bundle -> putStrLn (errorBundlePretty bundle)
    Right template -> TIO.putStr $ renderMustache template $ object
      [ "name"   .= ("John" :: Text)
      , "things" .= ["pen" :: Text, "candle", "egg"]
      ]
```

If I run the program, it prints the following:

```
Hi, John! You have:
  * pen
  * candle
  * egg
```

For more information about Mustache templates the following links may be
helpful:

* The official Mustache site: https://mustache.github.io/
* The manual: https://mustache.github.io/mustache.5.html
* The specification: https://github.com/mustache/spec
* Stack Builders Stache tutorial: https://www.stackbuilders.com/tutorials/haskell/mustache-templates/

## Compared to `mustache`

[`mustache`](https://hackage.haskell.org/package/mustache) is the other
Haskell implementation of Mustache. It parses templates with Parsec, whereas
`stache` uses Megaparsec, and the difference shows in two places.

The first is error messages. Megaparsec reports the line and the column of a
mistake, quotes the offending line, and says what it found and what it
expected instead. Here is what `stache` says about a page template whose
closing tag on line 30 is misspelled:

```
30:10:
   |
30 |       {{/coments}}
   |          ^^^^^^^^
unexpected "coments}"
expecting "comments"
```

`mustache` points past the mistake and describes it in terms of its internal
representation:

```
"page" (line 31, column 1):
Expected closing sequence for "NamedData ["coments"]" got "NamedData ["comments"]".
```

It also accepts some templates that are not valid, such as `{{name.}}`,
which `stache` rejects.

The second is performance. Megaparsec takes a run of plain text in one go,
whereas Parsec reads it one character at a time, so `stache` compiles
templates 1.6–1.8 times as fast as `mustache` and allocates less than half
as much memory doing so. Its renderer is about twice as fast as well:

| | `stache` | `mustache` |
|---|---:|---:|
| Compiling a page of 1.6 KB | 57 μs | 92 μs |
| Compiling a page of 32 KB | 1.49 ms | 2.69 ms |
| Rendering the page with 10 articles | 17.6 μs | 31.6 μs |
| Rendering the page with 100 articles | 171 μs | 373 μs |

*`stache` 2.5.1 and `mustache` 2.4.3.1, measured with tasty-bench and GHC
9.14.2, with every package compiled with `-O2`. Both render the same output,
and `mustache` renders from its own `Value`, converted from the Aeson one
beforehand.*

What `mustache` has and `stache` does not is lambdas, which `stache` leaves
out on purpose, as explained above.

## License

Copyright © 2016–present Mark Karpov

Distributed under the BSD 3-clause license.
