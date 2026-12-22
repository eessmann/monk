module PrivateDenseEvidence where

-- A caller that cannot name a proof or a pending update cannot keep one across
-- an invalidation, or coerce it to another world.
import Language.Bash.Plan.Normalize.State (DenseProof, DenseUpdate)
