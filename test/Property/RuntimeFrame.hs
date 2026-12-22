-- | Invariants of the compiler's names and runtime state, stated over
-- generated programs and observed only through the translation facade.
module Property.RuntimeFrame (runtimeFramePropertyTests) where

import Data.Char (isSpace)
import Data.Text qualified as T
import Language.Fish.DSL (identifier)
import Monk.Translation
import ShellSupport
import System.Exit (ExitCode (ExitSuccess))
import System.Process (proc, readCreateProcessWithExitCode)
import Test.QuickCheck.Monadic qualified as QCM
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck as QC

runtimeFramePropertyTests :: TestTree
runtimeFramePropertyTests =
  testGroup
    "Runtime frame"
    [ QC.testProperty "every admitted translation renders only valid identifiers" $
        QC.withMaxSuccess 150 $
          QC.forAllShrink genNamed shrinkNamed renderedIdentifiers,
      QC.testProperty "every child round trip keeps compiler-owned state" $
        QC.withMaxSuccess 40 $
          QC.forAllShrink genRoundTrip shrinkRoundTrip roundTrip
    ]

-- Rendered identifiers.

data Named = Named [NameUse] Bool
  deriving stock (Show)

-- | Each use puts one or two Bash names where Fish needs an identifier.
data NameUse
  = Assigned Text
  | Exported Text
  | Unset Text
  | Loop Text
  | Input Text
  | Counter Text
  | Array Text
  | Function Text Text
  | Captured Text
  | Child Text
  deriving stock (Show)

useName :: NameUse -> Text
useName = \case
  Assigned name -> name
  Exported name -> name
  Unset name -> name
  Loop name -> name
  Input name -> name
  Counter name -> name
  Array name -> name
  Function _ name -> name
  Captured name -> name
  Child name -> name

genNamed :: QC.Gen Named
genNamed = Named <$> (QC.chooseInt (1, 4) >>= \count -> QC.vectorOf count use) <*> QC.arbitrary
  where
    use =
      QC.oneof
        [ Assigned <$> name,
          Exported <$> name,
          Unset <$> name,
          Loop <$> name,
          Input <$> name,
          Counter <$> name,
          Array <$> name,
          Function <$> name <*> name,
          Captured <$> name,
          Child <$> name
        ]
    name = QC.frequency [(3, hostile), (3, spelled), (1, compilerOwned)]
    -- Fish control words and special variables that Bash accepts as names, and
    -- spellings that Bash itself rejects.
    hostile = QC.elements ["_", "__", "if", "end", "begin", "set", "status", "argv", "history", "fish_pid", "function", "IFS", "PWD", "9x", "a-b", "a.b", "caf\233"]
    spelled = toText <$> ((:) <$> QC.elements (letters <> "_") <*> (QC.chooseInt (0, 6) >>= \count -> QC.vectorOf count (QC.elements (letters <> "_0123456789"))))
    compilerOwned = ("__monk_plan_" <>) <$> QC.elements ["0_status", "0_", "1_ifs", "0_native_path", "00_x"]
    letters = ['a' .. 'z'] <> ['A' .. 'Z']

shrinkNamed :: Named -> [Named]
shrinkNamed (Named uses errexit) =
  [Named smaller errexit | smaller <- QC.shrinkList (const []) uses, not (null smaller)] <> [Named uses False | errexit]

renderNamed :: Named -> Text
renderNamed (Named uses errexit) = T.unlines (["set -e" | errexit] <> map statement uses)
  where
    statement = \case
      Assigned name -> name <> "=one; printf '%s' \"$" <> name <> "\""
      Exported name -> "export " <> name <> "=one"
      Unset name -> "unset " <> name <> "; printf '%s' \"${" <> name <> ":-none}\""
      Loop name -> "for " <> name <> " in one two; do printf '%s' \"$" <> name <> "\"; done"
      Input name -> "read -r " <> name <> " <<< one"
      Counter name -> name <> "=1; printf '%s' \"$((" <> name <> " += 1))\""
      Array name -> name <> "=(one two); " <> name <> "+=(three); printf '%s' \"${" <> name <> "[1]}\" \"${#" <> name <> "[@]}\""
      Function called name -> called <> "() { local " <> name <> "=one; printf '%s' \"$" <> name <> "\"; }; " <> called
      Captured name -> name <> "=\"$(printf one)\""
      Child name -> "(" <> name <> "=one; printf '%s' \"$" <> name <> "\")"

-- | Rejection is allowed, since many of these names conflict with Fish. An
-- admitted program is scanned, and parsed by Fish when it is available.
renderedIdentifiers :: Named -> QC.Property
renderedIdentifiers program = QCM.monadicIO $ do
  let source = renderNamed program
      Named uses _ = program
  QCM.monitor (QC.counterexample ("Bash program:\n" <> toString source))
  translated <- QCM.run (translateBashScript strictConfig "generated-names.bash" source)
  case translated of
    Left failure -> do
      QCM.monitor (QC.counterexample (show failure))
      QCM.monitor (QC.label "rejected")
    Right result -> do
      let rendered = renderTranslation result
          names = scannedNames rendered
          invalid = filter (not . validName) names
      QCM.monitor (QC.label "admitted")
      QCM.monitor (QC.counterexample ("Invalid names: " <> show invalid <> "\nGenerated Fish:\n" <> toString (T.take 8000 rendered)))
      QCM.assert (null invalid)
      -- The scanner must see the source names, or it would prove nothing. Only
      -- IFS is renamed, to the slot that owns it.
      QCM.assert (all (`elem` names) (filter (/= "IFS") (map useName uses)))
      enabled <- QCM.run shouldRunIntegration
      case enabled of
        Left reason -> QCM.monitor (QC.label ("Fish syntax check SKIPPED: " <> reason))
        Right () -> do
          (exit, _, message) <- QCM.run (readCreateProcessWithExitCode (proc "fish" ["--no-config", "--no-execute"]) (toString rendered))
          QCM.monitor (QC.counterexample ("Fish syntax: " <> message))
          QCM.assert (exit == ExitSuccess)
  where
    validName name = name /= "_" && isRight (identifier name)

-- | Every name that rendered Fish reads, or writes with @set@. Child programs
-- are embedded as literals, so a literal with a command in it is scanned too.
scannedNames :: Text -> [Text]
scannedNames rendered = concatMap wordNames tokens <> concatMap targets (commands tokens)
  where
    tokens = fishTokens (toString rendered)
    wordNames = \case
      Separator -> []
      Word literal references -> map toText references <> if "builtin " `T.isInfixOf` toText literal then scannedNames (toText literal) else []
    commands values = case break isSeparator values of
      (command, []) -> [command]
      (command, _ : rest) -> command : commands rest
    isSeparator = \case Separator -> True; Word {} -> False
    -- A target built from a variable has no name until the program runs.
    targets command = case dropWhile ((/= "set") . fst) [(toText literal, null references) | Word literal references <- command] of
      _ : operands ->
        let (flags, names) = span (("-" `T.isPrefixOf`) . fst) operands
            written = if any ((`elem` ["--query", "--erase"]) . fst) flags then names else take 1 names
         in [T.takeWhile (/= '[') name | (name, True) <- written]
      [] -> []

data Token
  = Separator
  | -- | The literal text of one word, and the variables it reads.
    Word String [String]

data Quoting = Unquoted | Doubled
  deriving stock (Eq)

-- | The stack holds the quoting around each open substitution or string, since
-- a substitution inside double quotes starts unquoted again.
fishTokens :: String -> [Token]
fishTokens = go [] [] []
  where
    flush literal references rest = [Word (reverse literal) (reverse references) | not (null literal && null references)] <> rest
    go :: [Quoting] -> String -> [String] -> String -> [Token]
    go stack literal references = \case
      [] -> flush literal references []
      '$' : '(' : rest | doubled -> separate (Unquoted : stack) rest
      '$' : rest ->
        let (name, remaining) = span nameCharacter rest
         in go stack literal ([name | not (null name)] <> references) remaining
      '"' : rest -> go (if doubled then drop 1 stack else Doubled : stack) literal references rest
      '\\' : 'n' : rest | not doubled -> go stack ('\n' : literal) references rest
      '\\' : character : rest | not doubled || character `elem` ("\\\"$" :: String) -> go stack (character : literal) references rest
      character : rest
        | doubled -> go stack (character : literal) references rest
        | character == '\'' -> quoted stack literal references rest
        | character == '(' -> separate (Unquoted : stack) rest
        | character == ')' -> separate (drop 1 stack) rest
        | character `elem` ("\n;|&" :: String) -> separate stack rest
        | isSpace character -> flush literal references (go stack [] [] rest)
        | otherwise -> go stack (character : literal) references rest
      where
        doubled = listToMaybe stack == Just Doubled
        separate next rest = flush literal references (Separator : go next [] [] rest)
    quoted stack literal references = \case
      [] -> flush literal references []
      '\'' : rest -> go stack literal references rest
      '\\' : character : rest | character `elem` ("\\'" :: String) -> quoted stack (character : literal) references rest
      character : rest -> quoted stack (character : literal) references rest
    -- Wider than an identifier, so that an invalid name is seen whole.
    nameCharacter character = not (isSpace character) && character `notElem` ("$'\"\\;|&()[]{}<>/" :: String)

-- Child round trips.

-- | State set before a child starts, the child, and what the child changes.
data RoundTrip = RoundTrip
  { parentState :: [Change],
    childBody :: ChildBody
  }
  deriving stock (Show)

data Change
  = Status Int
  | Pipefail Bool
  | Errexit Bool
  | FieldSeparator
  | BackgroundJob
  | ErrHandler
  | ExitHandler
  deriving stock (Show, Eq)

data ChildBody = ChildBody ChildForm [Change] (Maybe ChildBody)
  deriving stock (Show)

data ChildForm = Subshell | Substitution | PipelineStage
  deriving stock (Show, Eq, Enum, Bounded)

genRoundTrip :: QC.Gen RoundTrip
genRoundTrip = RoundTrip <$> changes 4 <*> body (1 :: Int)
  where
    changes most = QC.chooseInt (0, most) >>= \count -> QC.vectorOf count change
    change =
      QC.oneof
        [ Status <$> QC.chooseInt (0, 5),
          Pipefail <$> QC.arbitrary,
          Errexit <$> QC.arbitrary,
          pure FieldSeparator,
          pure BackgroundJob,
          pure ErrHandler,
          pure ExitHandler
        ]
    body depth =
      ChildBody
        <$> QC.elements [minBound .. maxBound]
        <*> changes (depth + 1)
        <*> (if depth == 0 then pure Nothing else QC.oneof [pure Nothing, Just <$> body (depth - 1)])

shrinkRoundTrip :: RoundTrip -> [RoundTrip]
shrinkRoundTrip (RoundTrip parent body) =
  [RoundTrip smaller body | smaller <- shrinkChanges parent] <> [RoundTrip parent smaller | smaller <- shrinkBody body]
  where
    shrinkChanges = QC.shrinkList (const [])
    shrinkBody (ChildBody form changes nested) =
      maybeToList nested
        <> [ChildBody form changes Nothing | isJust nested]
        <> [ChildBody form smaller nested | smaller <- shrinkChanges changes]
        <> [ChildBody form changes (Just smaller) | Just inner <- [nested], smaller <- shrinkBody inner]

-- | Both sides of each boundary report the state, so a lost or leaked value
-- changes the output or the exit status.
renderRoundTrip :: RoundTrip -> Text
renderRoundTrip (RoundTrip parent body) =
  T.unlines (map define [0 .. 5] <> ["value='a:b'", "job="] <> map change parent <> [child body, observe "parent", "false", "printf 'survived\\n'"])
  where
    -- Every child embeds its program, so a status comes from a function call
    -- instead of another child.
    define code = status code <> "() { return " <> show code <> "; }"
    status :: Int -> Text
    status code = "status" <> show code
    change = \case
      Status code -> status code
      Pipefail enabled -> "set " <> flag enabled <> "o pipefail"
      Errexit enabled -> "set " <> flag enabled <> "e"
      FieldSeparator -> "IFS=:"
      BackgroundJob -> "true & job=$!; wait \"$job\""
      ErrHandler -> "trap 'printf \"err:%s\\n\" \"$?\"' ERR"
      ExitHandler -> "trap 'printf \"exit:%s\\n\" \"$?\"' EXIT"
    flag enabled = if enabled then "-" else "+"
    child (ChildBody form changes nested) =
      let content = T.intercalate "; " ([observe "entry"] <> map change changes <> maybe [] (pure . child) nested <> [observe "child" | not (null changes)] <> [status 3])
       in case form of
            Subshell -> "(" <> content <> ")"
            Substitution -> "captured=\"$(" <> content <> ")\"; printf '%s:[%s]\\n' \"$?\" \"$captured\""
            PipelineStage -> "true | { " <> content <> "; }"
    observe :: Text -> Text
    observe side =
      T.intercalate
        "; "
        [ "printf '" <> side <> ":%s\\n' \"$?\"",
          "if " <> status 2 <> " | true; then printf 'last-stage\\n'; else printf 'pipefail\\n'; fi",
          "printf '<%s>' $value",
          "if test \"$!\" = \"$job\"; then printf 'same-job\\n'; else printf 'other-job\\n'; fi"
        ]

roundTrip :: RoundTrip -> QC.Property
roundTrip program = QCM.monadicIO $ do
  let source = renderRoundTrip program
  QCM.monitor (QC.counterexample ("Bash program:\n" <> toString source))
  translated <- QCM.run (translateBashScript strictConfig "generated-round-trip.bash" source)
  case translated of
    Left failure -> do
      QCM.monitor (QC.counterexample ("ADMISSION_REGRESSION: " <> show failure))
      QCM.assert False
    Right result -> do
      enabled <- QCM.run shouldRunIntegration
      case enabled of
        Left reason -> QCM.monitor (QC.label ("SKIPPED: " <> reason))
        Right () -> do
          environment <- QCM.run prepareEnv
          bash <- QCM.run (runShellWithMode ShellRunExec ShellBash environment source [] "")
          fish <- QCM.run (runShellWithMode ShellRunExec ShellFish environment (renderTranslation result) [] "")
          QCM.monitor (QC.counterexample ("\nBash: " <> show (observations bash) <> "\nFish: " <> show (observations fish)))
          QCM.assert (observations bash == observations fish)
  where
    observations result = (rrExit result, rrStdoutBytes result, rrStderrBytes result)
