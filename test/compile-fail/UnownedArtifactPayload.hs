module UnownedArtifactPayload where

-- Pairing a plan with arbitrary Fish needs the admission module, which the
-- compiler library keeps to itself.
import Monk.Compiler.Admission (draftArtifact)
