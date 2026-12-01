{- |
Module      : Canontra.Fingerprint.Structural
Description : F1 structural fingerprinting over normalized IR.

Structural fingerprints capture the computational skeleton of the code.
Formatting differences, trailing commas, indentation variants, and inline comments
dissolve away, leaving an invariant digest of statements, expressions, and bindings.
-}
module Canontra.Fingerprint.Structural
  ( computeF1
  , computeF1Normalized
  ) where

import Canontra.Canonical.FusedStream (fusedHashNormalizedProgram, fusedHashProgram)
import Canontra.IR.Program (Program)
import Canontra.Normalize.Normalize (CanonicalProgram)
import Canontra.Types (Fingerprint)

computeF1 :: Program -> Fingerprint -- e.g. computeF1 prog -> F1 hash
computeF1 = fusedHashProgram

-- | Compute F1 directly from an already-normalized 'CanonicalProgram'.
computeF1Normalized :: CanonicalProgram -> Fingerprint
computeF1Normalized = fusedHashNormalizedProgram
