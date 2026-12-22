module Unit.Refactor (unitRefactorTests) where

import Data.Char (isAlphaNum)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit as H

unitRefactorTests :: TestTree
unitRefactorTests =
  testGroup
    "Architecture boundaries"
    [ H.testCase "superseded semantic entry and rewrite walkers are retired" $ do
        forM_ ["compiler-src/Language/Fish/Translator.hs", "compiler-src/Language/Fish/Inline.hs", "compiler-src/Language/Fish/Translator/Hoist.hs", "compiler-src/Language/Fish/Translator/Commands/CommandTokens.hs"] $ \path -> do
          present <- doesFileExist path
          H.assertBool ("superseded semantic owner remains: " <> path) (not present),
      H.testCase "materialization does not reach the renderer or walk ShellCheck tokens" $ do
        files <- collectHsFiles "compiler-src/Language/Fish/Translator"
        forM_ files $ \path -> do
          contents <- source path
          let imports = mapMaybe importedModule (T.lines contents)
          H.assertEqual
            ("forbidden materializer import: " <> path)
            []
            (filter (\name -> any (`underModule` name) ["Language.Fish.Pretty", "ShellCheck.AST"]) imports),
      H.testCase "only the construction kit defines compiler-owned statement helpers" $ do
        files <- collectHsFiles "compiler-src/Language/Fish/Translator"
        H.assertBool "missing construction kit" (constructionKit `elem` files)
        forM_ (filter (/= constructionKit) files) $ \path -> do
          contents <- source path
          H.assertEqual ("local construction helper: " <> path) [] (filter (`elem` constructionHelpers) (topLevelBindings contents))
          H.assertEqual ("hand-built if statement: " <> path) [] (handBuiltIfs contents),
      H.testCase "renderer consumes the canonical structural DSL directly" $ do
        files <- collectHsFiles "compiler-src/Language/Fish/Pretty"
        H.assertBool "missing renderer modules" (not (null files))
        forM_ files $ \path -> do
          contents <- source path
          let imports = mapMaybe importedModule (T.lines contents)
          H.assertBool ("renderer bypasses canonical DSL: " <> path) ("Language.Fish.DSL.Internal" `elem` imports),
      H.testCase "semantic plan owns meaning without executable parser nodes" $ do
        contents <- source "compiler-src/Language/Bash/Plan.hs"
        H.assertBool "raw parser token import in semantic plan" (not ("import ShellCheck" `T.isInfixOf` contents))
        H.assertBool "raw executable token field in semantic plan" (not (":: Token" `T.isInfixOf` contents)),
      H.testCase "source discovery uses the authoritative normalization continuation" $ do
        contents <- source "src/Monk/Source.hs"
        H.assertBool "missing source normalization owner" ("beginNormalization" `T.isInfixOf` contents)
        H.assertBool "second source AST walker" (not ("import ShellCheck.AST" `T.isInfixOf` contents))
        H.assertBool "source rewrite after admission" (not ("rewriteSources" `T.isInfixOf` contents)),
      H.testCase "public Fish DSL hides raw constructors and lowering" $ do
        contents <- source "compiler-src/Language/Fish/DSL.hs"
        let exports = fst (T.breakOn "\nwhere" contents)
        H.assertEqual "unsafe public DSL export" [] (filter (`T.isInfixOf` exports) ["Unsafe", "lower"]),
      H.testCase "structural DSL nodes do not depend on the private renderer" $ do
        contents <- source "compiler-src/Language/Fish/DSL/Internal.hs"
        H.assertEqual
          "renderer dependency in structural DSL"
          []
          (filter (`T.isInfixOf` contents) ["import Language.Fish.Pretty", "Raw.Fish", "UnsafeExpr", "UnsafeCommand", "UnsafeStmt"]),
      H.testCase "private plan and publication modules remain private library modules" $ do
        contents <- source "monk.cabal"
        let public = fst (T.breakOn "  other-modules:" (fst (T.breakOn "  build-depends:" (snd (T.breakOn "\nlibrary\n" contents)))))
        H.assertEqual
          "private implementation exposed"
          []
          (filter (`T.isInfixOf` public) ["Language.Bash.Plan", "Language.Fish.DSL.Internal", "Monk.Output.Publication", "Monk.Source.Product"]),
      H.testCase "CLI publishes only a planned output product" $ do
        contents <- source "app/Main.hs"
        H.assertBool "CLI bypassed combined planning" ("planCombinedOutputBundle" `T.isInfixOf` contents)
        H.assertBool "CLI bypassed publication" ("publishOutputBundle" `T.isInfixOf` contents)
        H.assertBool "legacy source rewrite path returned" (not ("inlineSourceGraph" `T.isInfixOf` contents))
    ]

constructionKit :: FilePath
constructionKit = "compiler-src/Language/Fish/Translator/Statement.hs"

-- | The kit's own names, and the aliases under which copies used to live.
constructionHelpers :: [Text]
constructionHelpers = ["builtin", "builtinCommand", "set", "setList", "setSlot", "setValue", "variable", "bodyNE", "nonempty", "conditional", "choose"]

-- | Names with a top-level signature or equation: the first word of every
-- unindented line. Signatures may declare several names at once.
topLevelBindings :: Text -> [Text]
topLevelBindings contents = concatMap names (T.lines contents)
  where
    names line
      | T.null line || T.isPrefixOf " " line = []
      | (declared, signature) <- T.breakOn " ::" line, not (T.null signature) = map T.strip (T.splitOn "," declared)
      | otherwise = take 1 (T.words line)

-- | Code lines that build the Fish @if@ constructor. A case alternative that
-- only matches it, as the statistics fold does, is not a construction.
handBuiltIfs :: Text -> [Text]
handBuiltIfs contents = [line | line <- map T.strip (T.lines contents), not ("--" `T.isPrefixOf` line), "If" `elem` constructors line, not (matches line)]
  where
    constructors = T.split (not . isNameCharacter)
    isNameCharacter character = isAlphaNum character || character `elem` ['_', '\'', '.']
    matches line = "If " `T.isPrefixOf` line && " -> " `T.isInfixOf` line

source :: FilePath -> IO Text
source path = decodeUtf8 <$> readFileBS path

collectHsFiles :: FilePath -> IO [FilePath]
collectHsFiles directory = do
  names <- listDirectory directory
  concat <$> traverse child names
  where
    child name = do
      let path = directory </> name
      nested <- doesDirectoryExist path
      if nested then collectHsFiles path else pure [path | takeExtension path == ".hs"]

importedModule :: Text -> Maybe Text
importedModule line = case T.words line of
  "import" : "qualified" : name : _ -> Just name
  "import" : name : _ -> Just name
  _ -> Nothing

underModule :: Text -> Text -> Bool
underModule root name = name == root || (root <> ".") `T.isPrefixOf` name
