{-# LANGUAGE TemplateHaskell #-}
module Output (readUtf8, saveNew, review) where

import Itonami.Json (J, encode)
import Control.Exception (bracketOnError)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH.Syntax (addDependentFile, lift, runIO)
import System.Directory (doesPathExist, listDirectory, removeFile, renameFile)
import System.IO (hClose, hSetEncoding, hPutStr, openBinaryTempFile, utf8)
import System.FilePath (takeDirectory, takeFileName, equalFilePath)

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  bytes <- if path == "-" then BS.getContents else BS.readFile path
  case TE.decodeUtf8' bytes of
    Left _ -> fail (path ++ " must be UTF-8")
    Right t -> pure . T.unpack $ maybe t id (T.stripPrefix (T.singleton '\xfeff') t)

-- Write all bytes before installing the result. Inspect directory entries too
-- so that even a dangling symlink is treated as an occupied output name.
saveNew :: FilePath -> String -> IO ()
saveNew path payload = do
  vacant
  bracketOnError (openBinaryTempFile dir ".itonami.tmp")
    (\(p,h) -> hClose h >> removeFile p)
    (\(p,h) -> do
      hSetEncoding h utf8
      hPutStr h payload
      hClose h
      vacant
      renameFile p path)
  where
    dir = takeDirectory path
    vacant = do
      exists <- doesPathExist path
      occupied <- any (equalFilePath (takeFileName path)) <$> listDirectory dir
      when (exists || occupied) (fail ("choose a new output file: " ++ path))



-- Embed the offline editor. Replace the JSON data island, never executable JS.
template :: (String, String)
template = $(do
  let path = "studio/index.html"
      marker = T.pack "<script id=\"bundle\" type=\"application/json\">"
      close = T.pack "</script>"
  addDependentFile path
  raw <- runIO (BS.readFile path)
  html <- either (fail . show) pure (TE.decodeUtf8' raw)
  case T.splitOn marker html of
    [prefix,rest] -> case T.breakOn close rest of
      (_,suffix) | not (T.null suffix) -> lift (T.unpack (prefix <> marker),T.unpack suffix)
      _ -> fail "Unclosed studio bundle"
    _ -> fail "Expected exactly one studio bundle")

review :: J -> String
review packet = before ++ concatMap escape (encode packet) ++ after
  where
    (before,after) = template
    escape '<' = "\\u003c"
    escape '>' = "\\u003e"
    escape '&' = "\\u0026"
    escape '\x2028' = "\\u2028"
    escape '\x2029' = "\\u2029"
    escape c = [c]
