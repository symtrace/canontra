{-# LANGUAGE BangPatterns #-}
{- |
Module      : Canontra.Fingerprint.Bundle
Description : Orchestrator for all 9 polyglot fingerprint tiers and manifest construction.

This module unifies the full analysis pipeline for a given source unit across
Python, JavaScript, TypeScript, Go, and Rust. It normalizes the parsed AST
exactly once via 'CanonicalProgram' and feeds all structural/graph tiers in
a single fused pass.
-}
module Canontra.Fingerprint.Bundle
  ( computeBundle
  , computeBundleAndProgram
  , computeBundleFromCanonical
  , computeManifest
  , computeBundleFromSource
  , computeProgramFingerprints
  , computeWholeRepoBundleFromHashes
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Canontra.Fingerprint.CallGraph (computeFCGNormalized)
import Canontra.Fingerprint.Composite (computeF4)
import Canontra.Fingerprint.ControlFlow (computeFCFNormalized)
import Canontra.Fingerprint.DataFlow (computeFDFNormalized)
import Canontra.Fingerprint.Declaration (computeF2, extractDeclarations)
import Canontra.Fingerprint.Dependency (computeF3)
import Canontra.Fingerprint.Source (computeF0)
import Canontra.Fingerprint.Structural (computeF1Normalized)
import Canontra.Fingerprint.TypeContract (computeFT)
import Canontra.IR.Program (Program (..))
import Canontra.Normalize.Normalize (CanonicalProgram, toCanonicalProgram)
import Canontra.Normalize.Rules (engineName, engineVersion, normalizationVersion)
import Canontra.Parser.Polyglot (parsePolyglotByteString, parsePolyglotSource)
import Canontra.Types

-- | Compute multi-tier fingerprint bundle directly from an IR 'Program'
-- using single-pass normalization.
computeProgramFingerprints :: Program -> FingerprintBundle
computeProgramFingerprints prog =
  let !canonProg = toCanonicalProgram prog
      !f1  = computeF1Normalized canonProg
      !f2  = computeF2 prog
      !f3  = computeF3 prog
      !fcg = computeFCGNormalized canonProg
      !fcf = computeFCFNormalized canonProg
      !fdf = computeFDFNormalized canonProg
      !ft  = computeFT prog
      !f4  = computeF4 f1 f2 f3 fcg fcf fdf ft
  in FingerprintBundle f1 f1 f2 f3 fcg fcf fdf ft f4

computeBundleFromSource :: FilePath -> Text -> Either ParseError FingerprintBundle
computeBundleFromSource filePath src =
  computeBundle filePath (TE.encodeUtf8 src) src

computeBundle :: FilePath -> BS.ByteString -> Text -> Either ParseError FingerprintBundle
computeBundle filePath rawBytes src =
  fmap fst (computeBundleAndProgram filePath rawBytes src)

-- | Compute multi-tier fingerprint bundle from raw bytes, parsed 'Program',
-- and its single-pass 'CanonicalProgram'.
computeBundleFromCanonical :: BS.ByteString -> Program -> CanonicalProgram -> FingerprintBundle
computeBundleFromCanonical rawBytes prog !canonProg =
  let !f0  = computeF0 rawBytes
      !f1  = computeF1Normalized canonProg
      !f2  = computeF2 prog
      !f3  = computeF3 prog
      !fcg = computeFCGNormalized canonProg
      !fcf = computeFCFNormalized canonProg
      !fdf = computeFDFNormalized canonProg
      !ft  = computeFT prog
      !f4  = computeF4 f1 f2 f3 fcg fcf fdf ft
  in FingerprintBundle f0 f1 f2 f3 fcg fcf fdf ft f4

-- | Compute multi-tier fingerprint bundle and retain the parsed IR 'Program'.
computeBundleAndProgram :: FilePath -> BS.ByteString -> Text -> Either ParseError (FingerprintBundle, Program)
computeBundleAndProgram filePath rawBytes src = do
  prog <-
    if BS.null rawBytes && not (T.null src)
      then parsePolyglotSource filePath src
      else parsePolyglotByteString filePath rawBytes
  let !canonProg = toCanonicalProgram prog
      !bundle = computeBundleFromCanonical rawBytes prog canonProg
  Right (bundle, prog)

computeManifest :: FilePath -> BS.ByteString -> Text -> Either ParseError Manifest
computeManifest filePath rawBytes src = do
  (bundle, prog@(Program modules lang)) <- computeBundleAndProgram filePath rawBytes src
  let decls = extractDeclarations prog
      meta = ManifestMetadata
        { mmFileCount        = 1
        , mmModuleCount      = length modules
        , mmDeclarationCount = length decls
        }
  Right $ Manifest
    { mEngine               = engineName
    , mVersion              = engineVersion
    , mLanguage             = lang
    , mNormalizationVersion = normalizationVersion
    , mHashAlgorithm        = SHA256
    , mFingerprints         = bundle
    , mMetadata             = meta
    }

-- | Compute whole-repository composite bundle from constituent repository hashes.
computeWholeRepoBundleFromHashes :: Fingerprint -> Fingerprint -> Fingerprint -> WholeRepoBundle
computeWholeRepoBundleFromHashes fr fwcg fwdf =
  let combined = TE.encodeUtf8 (unFingerprint fr <> unFingerprint fwcg <> unFingerprint fwdf)
      fw4 = computeF0 combined
  in WholeRepoBundle fr fwcg fwdf fw4

