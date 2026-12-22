{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Every whole-artifact decision. A normalized plan becomes admissible
-- before anything is materialized; a complete draft becomes admitted after.
-- Only this module can build either witness, and each carries what it admits.
module Monk.Compiler.Admission
  ( -- * Preconditions
    AdmissiblePlan,
    admitPlan,
    admissibleNormalized,
    admissibleEffects,

    -- * Complete artifacts
    Artifact,
    draftArtifact,
    wrapArtifact,
    admitArtifact,
    artifactConfig,
    artifactEntry,
    artifactMembers,
    artifactDiagnostics,
    artifactRequirements,
    artifactStatistics,
    artifactMemberStatistics,
    sameArtifact,
  )
where

import Data.Map.Strict qualified as M
import Data.Set qualified as S
import GHC.Show (Show (showsPrec))
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Effects qualified as Effects
import Language.Fish.DSL.Internal (Script (..))
import Language.Fish.DSL.Name (identifierText)
import Language.Fish.Translator.Context (Materialization (..), planDiagnostic)
import Language.Fish.Translator.Frame (Frame, launchMetadata, sessionTransport)
import Language.Fish.Translator.Statistics (materializationStatistics)
import Monk.Compiler.Context
import Monk.Runtime.NativeTarget (runtimeABI)
import Monk.Translation.Types

type role AdmissiblePlan nominal nominal nominal nominal

-- | A plan that passed the preconditions, with the effects they judged.
data AdmissiblePlan owner target entry provider = AdmissiblePlan (P.OwnedPlan owner target entry provider Normalized) Effects.Effects

admissibleNormalized :: AdmissiblePlan owner target entry provider -> P.OwnedPlan owner target entry provider Normalized
admissibleNormalized (AdmissiblePlan normalized _) = normalized

admissibleEffects :: AdmissiblePlan owner target entry provider -> Effects.Effects
admissibleEffects (AdmissiblePlan _ effects) = effects

-- | Rules over the configuration, the plan's effects and its reserved names,
-- in reporting order. The plan supplies all three, so they cannot disagree.
--
-- This is the only session-entry decision: a draft requires a native session
-- exactly when its plan has the session effect.
admitPlan :: P.OwnedPlan owner target entry provider Normalized -> Either (NonEmpty Diagnostic) (AdmissiblePlan owner target entry provider)
admitPlan normalized = do
  rejectWhen (reserves launchMetadata) "launch-binding" "Source bindings may not overlap private standalone launch metadata"
  rejectWhen (sourceable && not (S.null (Effects.effectArrays effects))) "array-entry" "Owned arrays currently require standalone execution; caller contracts describe scalar bindings"
  rejectWhen (Effects.effectTraps effects && Effects.effectDirectory effects) "directory-trap-signal" "Directory operations combined with EXIT/ERR traps require shared stdio error-state ownership across signal callbacks"
  rejectWhen (sourceable && Effects.effectSession effects) "session-entry" "Session effects require standalone execution"
  rejectWhen (Effects.effectSession effects && reserves sessionTransport) "session-binding" "Source bindings may not overlap the private session transport"
  pure (AdmissiblePlan normalized effects)
  where
    effects = P.bodyEffects Effects.statementEffects (P.normalizedBody normalized)
    sourceable = entryMode (contextConfig (P.normalizedContext normalized)) == Sourceable
    reserves = any ((`S.member` P.normalizedReserved normalized) . identifierText)

rejectWhen :: Bool -> Text -> Text -> Either (NonEmpty Diagnostic) ()
rejectWhen violated code message = when violated (Left (planDiagnostic code message :| []))

data Payload = Payload
  { payloadEntry :: Script,
    payloadMembers :: Map FilePath Script,
    payloadDiagnostics :: [Diagnostic],
    payloadRequirements :: [RuntimeRequirement],
    payloadStatistics :: TranslationStatistics,
    payloadMemberStatistics :: Map FilePath TranslationStatistics,
    payloadFrame :: Frame
  }
  deriving stock (Show, Eq)

type role Artifact nominal nominal nominal nominal nominal

data Artifact owner target entry provider (phase :: Phase) where
  DraftArtifact :: Context owner target entry provider -> Payload -> Artifact owner target entry provider Draft
  AdmittedArtifact :: Context owner target entry provider -> Payload -> Artifact owner target entry provider Admitted

instance Show (Artifact owner target entry provider phase) where
  showsPrec precedence artifact = showsPrec precedence (configOf artifact, payloadOf artifact)

-- | A complete draft: the entry, and everything its materialization
-- accumulated. No path can state requirements of its own; the rank only orders
-- how they are reported, with ties in program order. The types do not tie the
-- entry or the state to the plan: "Monk.Compiler.Artifact" is the only caller,
-- and materializes both from the plan it passes.
draftArtifact :: (RuntimeProgram -> Int) -> AdmissiblePlan owner target entry provider -> Script -> Materialization scope -> Artifact owner target entry provider Draft
draftArtifact rank admissible entry final =
  DraftArtifact
    (P.normalizedContext (admissibleNormalized admissible))
    (measuredPayload (materialFrame final) entry members (materialDiagnostics final) requirements)
  where
    members = fmap (MkScript . (: [])) (materialModules final)
    requirements = [MkRuntimeRequirement program uses | (program, uses) <- sortOn (rank . fst) (M.toAscList (materialRequirements final))]

-- | A new draft whose entry reaches the admitted one as a member at the given
-- path. Requirements and diagnostics stay with the artifact.
wrapArtifact :: FilePath -> Script -> Artifact owner target entry provider Admitted -> Artifact owner target entry provider Draft
wrapArtifact path entry (AdmittedArtifact context payload) =
  DraftArtifact context (measuredPayload (payloadFrame payload) entry members (payloadDiagnostics payload) (payloadRequirements payload))
  where
    members = M.insert path (payloadEntry payload) (payloadMembers payload)

measuredPayload :: Frame -> Script -> Map FilePath Script -> [Diagnostic] -> [RuntimeRequirement] -> Payload
measuredPayload frame entry members diagnostics requirements =
  Payload entry members diagnostics requirements (statistics entry) (fmap statistics members) frame
  where
    statistics = materializationStatistics frame

-- | Capability checks cover the one requirement registry accumulated while
-- constructing the entry, modules and embedded child bodies. Statistics force
-- structural traversal of that complete artifact before admission succeeds.
admitArtifact :: Artifact owner target entry provider Draft -> Either (NonEmpty Diagnostic) (Artifact owner target entry provider Admitted)
admitArtifact (DraftArtifact context payload) = do
  traverse_ (checkRequirement (contextConfig context) . requirementProgram) (payloadRequirements payload)
  payloadStatistics payload `seq` traverse_ (\statistics -> statistics `seq` pure ()) (M.elems (payloadMemberStatistics payload))
  pure (AdmittedArtifact context payload)

checkRequirement :: TranslateConfig -> RuntimeProgram -> Either (NonEmpty Diagnostic) ()
checkRequirement config = \case
  RequiresFishFeature feature -> supported (profileSupportsFishFeature (targetProfile config) feature) (fishFeatureName feature)
  RequiresPlatformCapability capability -> supported (profileSupportsPlatformCapability (targetProfile config) capability) (platformCapabilityName capability)
  RequiresCommand _ -> pure ()
  RequiresNativeRuntime abi profile _ -> rejectWhen (abi /= runtimeABI || profile /= targetProfile config) "native-runtime-capability" "Native runtime ABI/profile is incompatible"
  where
    supported available feature = rejectWhen (not available) "target-capability" ("Target profile does not support " <> feature)

configOf :: Artifact owner target entry provider phase -> TranslateConfig
configOf artifact = case artifact of
  DraftArtifact context _ -> contextConfig context
  AdmittedArtifact context _ -> contextConfig context

payloadOf :: Artifact owner target entry provider phase -> Payload
payloadOf (DraftArtifact _ payload) = payload
payloadOf (AdmittedArtifact _ payload) = payload

artifactConfig :: Artifact owner target entry provider Admitted -> TranslateConfig
artifactConfig = configOf

artifactEntry :: Artifact owner target entry provider Admitted -> Script
artifactEntry = payloadEntry . payloadOf

artifactMembers :: Artifact owner target entry provider Admitted -> Map FilePath Script
artifactMembers = payloadMembers . payloadOf

artifactDiagnostics :: Artifact owner target entry provider Admitted -> [Diagnostic]
artifactDiagnostics = payloadDiagnostics . payloadOf

artifactRequirements :: Artifact owner target entry provider Admitted -> [RuntimeRequirement]
artifactRequirements = payloadRequirements . payloadOf

artifactStatistics :: Artifact owner target entry provider Admitted -> TranslationStatistics
artifactStatistics = payloadStatistics . payloadOf

artifactMemberStatistics :: Artifact owner target entry provider Admitted -> Map FilePath TranslationStatistics
artifactMemberStatistics = payloadMemberStatistics . payloadOf

sameArtifact :: Artifact owner target entry provider phase -> Artifact otherOwner otherTarget otherEntry otherProvider otherPhase -> Bool
sameArtifact left right = configOf left == configOf right && payloadOf left == payloadOf right
