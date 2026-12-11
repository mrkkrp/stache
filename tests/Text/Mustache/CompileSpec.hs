{-# LANGUAGE OverloadedStrings #-}

module Text.Mustache.CompileSpec
  ( main,
    spec,
  )
where

import Control.Exception (Exception (..), try)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Map qualified as M
import Data.Text.IO qualified as T
import System.Directory (createDirectory, makeAbsolute)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Text.Megaparsec (errorBundlePretty)

import Text.Mustache.Compile
import Text.Mustache.Type

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "compileMustacheText" $ do
    it "compiles a template and selects it" $
      compileMustacheText "bar" "And this is the {{bar}}.\n"
        `shouldBe` Right barTemplate
    it "reports parse errors without a file name" $
      either errorBundlePretty (const "") (compileMustacheText "x" "{{#x}}")
        `shouldSatisfy` isPrefixOf "1:7:\n"
  describe "isMustacheFile" $ do
    it "accepts files with the extension mustache" $ do
      isMustacheFile "foo.mustache" `shouldBe` True
      isMustacheFile "templates/foo.mustache" `shouldBe` True
    it "rejects files with other extensions or none" $ do
      isMustacheFile "foo.mustache.bak" `shouldBe` False
      isMustacheFile "foo.txt" `shouldBe` False
      isMustacheFile "foo" `shouldBe` False
  around withTemplates $ do
    describe "compileMustacheFile" $ do
      it "compiles a template and names it after the file" $ \dir ->
        compileMustacheFile (dir </> "foo.mustache")
          `shouldReturn` fooTemplate
      it "throws parse errors that name the file" $ \dir -> do
        let path = dir </> "broken" </> "invalid.mustache"
        r <- try (compileMustacheFile path)
        case r of
          Left e ->
            displayException (e :: MustacheException)
              `shouldSatisfy` isPrefixOf (path <> ":1:9:\n")
          Right _ -> expectationFailure "the template compiles"
    describe "getMustacheFilesInDir" $
      it "finds the templates in the directory but not deeper" $ \dir -> do
        expected <-
          mapM (makeAbsolute . (dir </>)) ["bar.mustache", "foo.mustache"]
        sort <$> getMustacheFilesInDir dir `shouldReturn` expected
    describe "getMustacheFilesInDir'" $
      it "finds the files that satisfy the predicate" $ \dir -> do
        expected <- makeAbsolute (dir </> "notes.txt")
        getMustacheFilesInDir' (".txt" `isSuffixOf`) dir
          `shouldReturn` [expected]
    describe "compileMustacheDir" $ do
      it "compiles the templates and selects one" $ \dir ->
        compileMustacheDir "foo" dir
          `shouldReturn` (fooTemplate <> barTemplate)
      it "throws parse errors" $ \dir ->
        compileMustacheDir "invalid" (dir </> "broken")
          `shouldThrow` \(MustacheParserException _) -> True
    describe "compileMustacheDir'" $
      it "compiles the templates that satisfy the predicate" $ \dir ->
        compileMustacheDir' ("bar.mustache" `isSuffixOf`) "bar" dir
          `shouldReturn` barTemplate

-- | Run an action with a directory that holds two templates, a file that
-- is not one, a directory with the extension of templates, and an invalid
-- template in a subdirectory.
withTemplates :: (FilePath -> IO ()) -> IO ()
withTemplates action =
  withSystemTempDirectory "stache" $ \dir -> do
    T.writeFile (dir </> "foo.mustache") "This is the foo.\n"
    T.writeFile (dir </> "bar.mustache") "And this is the {{bar}}.\n"
    T.writeFile (dir </> "notes.txt") "Not a template.\n"
    createDirectory (dir </> "dir.mustache")
    createDirectory (dir </> "broken")
    T.writeFile (dir </> "broken" </> "invalid.mustache") "{{#foo}}"
    action dir

fooTemplate :: Template
fooTemplate =
  Template "foo" $
    M.singleton "foo" [TextBlock "This is the foo.\n"]

barTemplate :: Template
barTemplate =
  Template "bar" $
    M.singleton
      "bar"
      [ TextBlock "And this is the ",
        EscapedVar (Key ["bar"]),
        TextBlock ".\n"
      ]
