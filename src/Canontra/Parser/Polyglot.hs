{- |
Module      : Canontra.Parser.Polyglot
Description : Polyglot source ingestion router across Python, JS, TS, Go, and Rust.

Routes source files to the appropriate zero-span parser based on file extension
or explicit language specification.
-}
module Canontra.Parser.Polyglot
  ( parsePolyglotSource
  , parsePolyglotSourceWithLang
  , parsePolyglotByteString
  , parsePolyglotByteStringWithLang
  , detectLanguage
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath (takeExtension)

import Canontra.IR.Program (Program)
import Canontra.Parser.FastPython (parseFastPythonByteString, parseFastPythonSource)
import Canontra.Parser.Go (parseGoByteString, parseGoSource)
import Canontra.Parser.JS (parseJSByteString, parseJSSource)
import Canontra.Parser.Rust (parseRustByteString, parseRustSource)
import Canontra.Types (LanguageTag (..), ParseError (..))

-- | Ingest and parse a polyglot source file by auto-detecting language from extension.
parsePolyglotSource :: FilePath -> Text -> Either ParseError Program
parsePolyglotSource filePath input =
  let lang = detectLanguage filePath
  in parsePolyglotSourceWithLang lang filePath input

-- | Parse source text using an explicitly declared language.
parsePolyglotSourceWithLang :: LanguageTag -> FilePath -> Text -> Either ParseError Program
parsePolyglotSourceWithLang lang filePath input = case lang of
  LangPython     -> parseFastPythonSource filePath input
  LangJavaScript -> parseJSSource filePath input
  LangTypeScript -> parseJSSource filePath input
  LangGo         -> parseGoSource filePath input
  LangRust       -> parseRustSource filePath input
  LangUnknown _  -> parseFastPythonSource filePath input

-- | Parse raw source ByteString directly via SIMD-classified byte-slice parsers.
parsePolyglotByteString :: FilePath -> BS.ByteString -> Either ParseError Program
parsePolyglotByteString filePath rawBytes =
  let lang = detectLanguage filePath
  in parsePolyglotByteStringWithLang lang filePath rawBytes

-- | Parse raw source ByteString directly using an explicitly declared language.
parsePolyglotByteStringWithLang :: LanguageTag -> FilePath -> BS.ByteString -> Either ParseError Program
parsePolyglotByteStringWithLang lang filePath rawBytes = case lang of
  LangPython     -> parseFastPythonByteString filePath rawBytes
  LangJavaScript -> parseJSByteString filePath rawBytes
  LangTypeScript -> parseJSByteString filePath rawBytes
  LangGo         -> parseGoByteString filePath rawBytes
  LangRust       -> parseRustByteString filePath rawBytes
  LangUnknown _  -> parseFastPythonByteString filePath (if BS.null rawBytes then TE.encodeUtf8 T.empty else rawBytes)

-- | Detect the programming language from a file path extension.
detectLanguage :: FilePath -> LanguageTag
detectLanguage path =
  let ext = T.toLower (T.pack (takeExtension path))
  in case ext of
      ".py"  -> LangPython
      ".pyi" -> LangPython
      ".js"  -> LangJavaScript
      ".jsx" -> LangJavaScript
      ".mjs" -> LangJavaScript
      ".cjs" -> LangJavaScript
      ".ts"  -> LangTypeScript
      ".tsx" -> LangTypeScript
      ".go"  -> LangGo
      ".rs"  -> LangRust
      _      -> LangPython
