{-# LANGUAGE OverloadedStrings #-}

module CrossWorldDenseProof where

import Language.Bash.Plan.Normalize.State
  ( Normalization,
    lookupDense,
    transitionDense,
    unsetBindings,
    withNormalizationFacts,
    writeDenseAt,
  )

-- A real invalidation opens a new fact world. The old proof cannot establish
-- density for that world's write consumer, even when the variable name agrees.
invalid :: Normalization scope -> Either () (Normalization scope)
invalid before = withNormalizationFacts before $ \oldFacts -> do
  proof <- maybe (Left ()) Right (lookupDense oldFacts "values")
  let after = unsetBindings ["values"] before
  transitionDense (\currentFacts -> maybe (Left ()) Right (writeDenseAt currentFacts proof 0)) after
