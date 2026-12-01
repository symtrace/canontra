{- |
Module      : Canontra.Normalize.Rules
Description : Version constants and AST normalization rewrite rules.

Contains core normalization definitions for canontra v0.4.0,
including docstring identification predicates, harness schema versions,
and semantic transformation rules.
-}
module Canontra.Normalize.Rules
  ( engineVersion
  , engineName
  , normalizationVersion
  , snapSchemaVersion
  , snapStability
  , isDocstring
  ) where

import Data.Text (Text)

import Canontra.IR.Expression

engineVersion :: Text
engineVersion = "0.4.0"

normalizationVersion :: Text
normalizationVersion = "0.4.0"

engineName :: Text
engineName = "canontra"

-- | Schema version emitted by the stateless @canontra snap@ AI harness subsystem.
snapSchemaVersion :: Text
snapSchemaVersion = "0.1-alpha"

-- | Stability tier identifier for @canontra snap@.
snapStability :: Text
snapStability = "alpha"

isDocstring :: Stmt -> Bool
isDocstring (StmtExpr (ExprLit (LitString _))) = True
isDocstring _                                 = False
