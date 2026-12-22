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
      H.testCase "materialization parses no source name" $ do
        files <- collectHsFiles "compiler-src/Language/Fish/Translator"
        forM_ (files <> compilerFiles) $ \path -> do
          contents <- source path
          H.assertEqual
            ("name parser reached from materialization: " <> path)
            []
            [line | line <- codeLines contents, any (`elem` nameTokens line) ["identifier", "commandName", "sourceName", "callName"]],
      H.testCase "only the construction kit builds compiler-owned statements" $ do
        files <- collectHsFiles "compiler-src/Language/Fish/Translator"
        H.assertBool "missing construction kit" (constructionKit `elem` files)
        H.assertBool "missing structural statistics" (structuralFold `elem` files)
        kit <- kitBindings <$> source constructionKit
        H.assertBool "unread construction kit" (all (`elem` kit) ["builtin", "assign", "countOf"])
        forM_ (filter (/= constructionKit) (files <> compilerFiles)) $ \path -> do
          contents <- source path
          H.assertEqual ("local construction helper: " <> path) [] (filter (`elem` kit) (topLevelBindings contents))
          unless (path == structuralFold) $
            H.assertEqual ("hand-built statement or reference: " <> path) [] (handBuilt contents),
      H.testCase "the construction fence recognises copied and inlined helpers" $ do
        let caught line = H.assertEqual ("not caught: " <> toString line) [line] (handBuilt line)
            allowed line = H.assertEqual ("wrongly caught: " <> toString line) [] (handBuilt line)
        mapM_
          caught
          [ "store name value = builtin \"set\" [nameArg name, arg value]",
            "exists = builtin \"set\" [arg (ExprLiteral \"--query\"), arg (ExprLiteral (identifierText target <> \"[1]\"))]",
            "pure (ExprQuotedCommandSubst (builtin \"count\" [arg values] :| []))",
            "current = ExprQuotedVariable (VarIndex \"argv\" (IndexSingle (ExprNumLiteral index)))",
            "run name arguments = Stmt (Decorated DecBuiltin (Command name arguments))",
            "write name value = Stmt (Set [] name value)",
            "choose predicate yes = Stmt (If predicate yes [] [])"
          ]
        mapM_
          allowed
          [ "assign [SetLocal] name (ExprLiteral \"0\")",
            "import Data.Set qualified as S",
            "-- a builtin \"set\" command"
          ],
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

-- | The statistics fold matches every constructor and builds none.
structuralFold :: FilePath
structuralFold = "compiler-src/Language/Fish/Translator/Statistics.hs"

-- | Compiler modules outside the materializer that also emit Fish.
compilerFiles :: [FilePath]
compilerFiles = ["compiler-src/Monk/Compiler/Admission.hs", "compiler-src/Monk/Compiler/Artifact.hs"]

-- | Everything the kit defines, read from the kit so a new helper is fenced
-- without a second list.
kitBindings :: Text -> [Text]
kitBindings contents = [name | name <- topLevelBindings contents, name `notElem` ["module", "import", "where", ")", "--", "{-#"]]

-- | Names with a top-level signature or equation: the first word of every
-- unindented line. Signatures may declare several names at once.
topLevelBindings :: Text -> [Text]
topLevelBindings contents = concatMap names (T.lines contents)
  where
    names line
      | T.null line || T.isPrefixOf " " line = []
      | (declared, signature) <- T.breakOn " ::" line, not (T.null signature) = map T.strip (T.splitOn "," declared)
      | otherwise = take 1 (T.words line)

-- | Code lines that spell a form the kit owns: a conditional, a decorated or
-- assigning command, a variable reference, or a call of @set@ or @count@.
-- Every copy of a kit helper has to use one of them, whatever its name.
handBuilt :: Text -> [Text]
handBuilt contents = filter owned (codeLines contents)
  where
    owned line = any (`elem` nameTokens line) kitConstructors || any (`T.isInfixOf` line) ["Stmt (Set ", "\"set\"", "\"count\""]
    kitConstructors = ["If", "DecBuiltin", "DecCommand", "ExprVariable", "ExprQuotedVariable", "VarAll", "VarScalar", "VarIndex"]

-- | Stripped lines without whole-line comments.
codeLines :: Text -> [Text]
codeLines contents = [line | line <- map T.strip (T.lines contents), not ("--" `T.isPrefixOf` line)]

-- | The Haskell names and qualified names on a line.
nameTokens :: Text -> [Text]
nameTokens = T.split (\character -> not (isAlphaNum character || character `elem` ['_', '\'', '.']))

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
