module TransplantFlowFacts where

import Language.Bash.Plan.Normalize.State

-- Facts proved before an invalidation cannot be put back after it.
invalid :: Normalization scope -> Normalization scope -> Normalization scope
invalid (Normalization _ _ facts _) (Normalization context place _ discoveries) =
  Normalization context place facts discoveries
