{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Text.Mustache.Compile.THSpec
  ( main,
    spec,
  )
where

import Control.Exception (IOException, evaluate, finally, try)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Map qualified as M
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax qualified as TH
import System.IO
import System.IO.Temp (withSystemTempFile)
import Test.Hspec

import Text.Mustache.Compile.TH qualified as TH
import Text.Mustache.Fixtures
import Text.Mustache.Type

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "mustache" $ do
    it "compiles template using QuasiQuotes at compile time" $
      [TH.mustache|From Quasi-Quote!
|]
        `shouldBe` qqTemplate
    it "builds the expression of the template" $ do
      e <- TH.runQ (quoteExp TH.mustache "From Quasi-Quote!\n")
      e' <- TH.lift qqTemplate
      e `shouldBe` e'
    it "rejects use in patterns, types, and declarations" $ do
      let unsupported = errorCall "This usage is not supported."
      evaluate (quotePat TH.mustache "") `shouldThrow` unsupported
      evaluate (quoteType TH.mustache "") `shouldThrow` unsupported
      evaluate (quoteDec TH.mustache "") `shouldThrow` unsupported
  describe "compileMustacheText" $ do
    it "compiles template from text at compile time" $
      $(TH.compileMustacheText "foo" "This is the ‘foo’.\n")
        `shouldBe` fooTemplate
    it "builds the expression of the template" $ do
      e <- TH.runQ (TH.compileMustacheText "foo" "This is the ‘foo’.\n")
      e' <- TH.lift fooTemplate
      e `shouldBe` e'
    it "reports parse errors with the lines after the first indented" $ do
      (r, reported) <-
        capturingStderr . try $
          TH.runQ (TH.compileMustacheText "foo" "{{#foo}}")
      (r :: Either IOException TH.Exp) `shouldSatisfy` isLeft
      let indented = "1:9:\n          |\n        1 | {{#foo}}\n"
      reported `shouldSatisfy` isInfixOf indented
  describe "compileMustacheFile"
    $ it "compiles template from file at compile time"
    $ $(TH.compileMustacheFile "templates/foo.mustache")
      `shouldBe` fooTemplate
  describe "compileMustacheDir"
    $ it "compiles templates from directory at compile time"
    $ $(TH.compileMustacheDir "foo" "templates/")
      `shouldBe` (fooTemplate <> barTemplate)
  describe "Lift instances" $ do
    it "lift nodes of every kind at compile time" $
      $(TH.lift nodes) `shouldBe` nodes
    it "liftTyped nodes of every kind at compile time" $
      $$(TH.liftTyped nodes) `shouldBe` nodes
    it "lift and liftTyped a template at compile time" $ do
      $(TH.lift (Template "foo" (M.singleton "foo" nodes)))
        `shouldBe` Template "foo" (M.singleton "foo" nodes)
      $$(TH.liftTyped (Template "foo" (M.singleton "foo" nodes)))
        `shouldBe` Template "foo" (M.singleton "foo" nodes)
    it "lift and liftTyped a key at compile time" $ do
      $(TH.lift (Key ["foo", "bar"])) `shouldBe` Key ["foo", "bar"]
      $$(TH.liftTyped (Key ["foo", "bar"])) `shouldBe` Key ["foo", "bar"]
    it "lift and liftTyped a name at compile time" $ do
      $(TH.lift (PName "foo")) `shouldBe` PName "foo"
      $$(TH.liftTyped (PName "foo")) `shouldBe` PName "foo"

-- | Run an action and return what it writes to the standard error.
capturingStderr :: IO a -> IO (a, String)
capturingStderr action =
  withSystemTempFile "stderr" $ \_ h -> do
    saved <- hDuplicate stderr
    hDuplicateTo h stderr
    x <- action `finally` (hFlush stderr >> hDuplicateTo saved stderr)
    hSeek h AbsoluteSeek 0
    s <- hGetContents' h
    return (x, s)

qqTemplate :: Template
qqTemplate =
  Template "quasi-quoted" $
    M.singleton "quasi-quoted" [TextBlock "From Quasi-Quote!\n"]

fooTemplate :: Template
fooTemplate =
  Template "foo" $
    M.singleton "foo" [TextBlock "This is the ‘foo’.\n"]

barTemplate :: Template
barTemplate =
  Template "bar" $
    M.singleton "bar" [TextBlock "And this is the ‘bar’.\n"]
