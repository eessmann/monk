{-# LANGUAGE DataKinds #-}

module UnadmittedPlanMaterialization where

import Data.List.NonEmpty (NonEmpty)
import Language.Bash.Plan (OwnedPlan)
import Monk.Compiler.Artifact (Artifact, Phase (Draft, Normalized), materializeArtifact)
import Monk.Translation.Types (Diagnostic)

invalid :: OwnedPlan owner target entry provider Normalized -> Either (NonEmpty Diagnostic) (Artifact owner target entry provider Draft)
invalid = materializeArtifact False
