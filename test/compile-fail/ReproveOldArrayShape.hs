module ReproveOldArrayShape where

import Language.Bash.Plan.Facts (ArrayShape)
import Language.Bash.Plan.Name (SourceName)
import Language.Bash.Plan.Normalize.State (DenseFailure, Normalization, updateDense)

-- An array shape read earlier is not a write, so a caller cannot use one to
-- establish density in the current world.
invalid :: SourceName -> ArrayShape -> Normalization scope -> Either DenseFailure (Normalization scope)
invalid = updateDense
