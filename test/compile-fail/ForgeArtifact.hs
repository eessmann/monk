{-# LANGUAGE DataKinds #-}

module ForgeArtifact where

import Monk.Compiler.Artifact

-- The artifact interface exports the phases, never their constructors.
forge :: Artifact owner target entry provider Draft -> Artifact owner target entry provider Admitted
forge (DraftArtifact context payload) = AdmittedArtifact context payload
