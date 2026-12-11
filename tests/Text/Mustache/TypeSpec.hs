{-# LANGUAGE OverloadedStrings #-}

module Text.Mustache.TypeSpec
  ( main,
    spec,
  )
where

import Control.DeepSeq (rnf)
import Control.Exception (evaluate)
import Data.Map qualified as M
import Language.Haskell.TH.Syntax qualified as TH
import Test.Hspec

import Text.Mustache.Fixtures
import Text.Mustache.Type

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "Template instances" $
    context "the Semigroup instance" $ do
      it "the resulting template inherits focus of the left one" $
        templateActual (templateA <> templateB)
          `shouldBe` templateActual templateA
      it "the resulting template merges caches with left bias" $
        templateCache (templateA <> templateB)
          `shouldBe` M.fromList
            [ ("c", [TextBlock "foo"]),
              ("d", [TextBlock "bar"]),
              ("e", [TextBlock "baz"])
            ]
  describe "Key instances"
    $ context "the NFData instance"
    $ it "evaluates every part of the key"
    $ evaluate (rnf (Key ["foo", error "boom"]))
      `shouldThrow` errorCall "boom"
  describe "PName instances" $ do
    context "the IsString instance"
      $ it "makes a name of the string"
      $ unPName "foo" `shouldBe` "foo"
    context "the NFData instance"
      $ it "evaluates the name"
      $ evaluate (rnf (PName (error "boom")))
        `shouldThrow` errorCall "boom"
  describe "Lift instances" $ do
    it "liftTyped agrees with lift for Template" $
      liftTypedAgrees templateA
    it "liftTyped agrees with lift for Node" $
      mapM_ liftTypedAgrees nodes
    it "liftTyped agrees with lift for Key" $
      mapM_ liftTypedAgrees [Key [], Key ["foo", "bar"]]
    it "liftTyped agrees with lift for PName" $
      liftTypedAgrees ("foo" :: PName)
  describe "showKey" $ do
    context "when the key has no elements in it"
      $ it "is rendered correctly"
      $ showKey (Key []) `shouldBe` "<implicit>"
    context "when the key has some elements" $
      it "is rendered correctly" $ do
        showKey (Key ["boo"]) `shouldBe` "boo"
        showKey (Key ["foo", "bar"]) `shouldBe` "foo.bar"
        showKey (Key ["baz", "baz", "quux"]) `shouldBe` "baz.baz.quux"
  describe "displayMustacheWarning" $ do
    it "renders “not found” warning correctly" $
      displayMustacheWarning (MustacheVariableNotFound (Key ["foo"]))
        `shouldBe` "Referenced value was not provided, key: foo"
    it "renders “directly rendered value” warning correctly" $
      displayMustacheWarning (MustacheDirectlyRenderedValue (Key ["foo"]))
        `shouldBe` "Complex value rendered as such, key: foo"

-- | Check that 'TH.liftTyped' builds the same expression as 'TH.lift'.
liftTypedAgrees :: TH.Lift a => a -> Expectation
liftTypedAgrees x = do
  e <- TH.lift x
  e' <- TH.unType <$> TH.examineCode (TH.liftTyped x)
  e' `shouldBe` e

templateA :: Template
templateA =
  Template "a" $
    M.fromList
      [ ("c", [TextBlock "foo"]),
        ("d", [TextBlock "bar"])
      ]

templateB :: Template
templateB =
  Template "b" $
    M.fromList
      [ ("c", [TextBlock "bar"]),
        ("e", [TextBlock "baz"])
      ]
