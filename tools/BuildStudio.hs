-- Rebuild the self-contained editor and landing page from the same traces.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, copyFile)
import System.FilePath ((</>))
import System.Environment (getArgs)
import Control.Monad (when)
import Commands (bundle)
import Itonami.Json (J(..), encode, decode)
import Itonami.Project (Project, parseProject, period)

readSource :: FilePath -> IO T.Text
readSource file = do
  bs <- BS.readFile file
  src <- either (fail . show) pure (TE.decodeUtf8' bs)
  pure (T.replace (T.pack "\r\n") (T.singleton '\n') src)

project :: FilePath -> IO Project
project file = readSource file >>= either fail pure . (parseProject =<<) . decode . T.unpack

subst :: String -> T.Text -> T.Text -> IO T.Text
subst marker v source = case T.splitOn (T.pack marker) source of
  [before, after] -> pure (before <> v <> after)
  _ -> fail ("Expected exactly one " ++ marker)

safe :: J -> T.Text
safe = T.pack . concatMap escape . encode
  where
    escape '<' = "\\u003c"
    escape '>' = "\\u003e"
    escape '&' = "\\u0026"
    escape '\x2028' = "\\u2028"
    escape '\x2029' = "\\u2029"
    escape c = [c]

writeSource :: FilePath -> T.Text -> IO ()
writeSource f = BS.writeFile f . TE.encodeUtf8

main :: IO ()
main = do
  args <- getArgs
  let deploy = case args of [dir] -> Just dir; _ -> Nothing
  when (length args > 1) (fail "Usage: BuildStudio.hs [site-directory]")
  a <- project "examples/bellwater.json"
  b <- project "examples/delayed.json"
  packet <- either fail (pure . safe) (bundle a (period a) (Just b))
  scene <- readSource "studio/bellwater.js"
  shell <- readSource "studio/shell.html"
  css <- readSource "studio/style.css"
  runtime <- readSource "studio/rehearsal.js"
  sound <- readSource "studio/sound.js"
  editor <- readSource "studio/editor.js"
  page <- subst "@@STYLE@@" css shell >>= subst "@@RUNTIME@@" runtime
       >>= subst "@@SCENE@@" scene >>= subst "@@SOUND@@" sound >>= subst "@@EDITOR@@" editor >>= subst "@@BUNDLE@@" packet
  writeSource "studio/index.html" page
  case deploy of
    Nothing -> pure ()
    Just dir -> do
      createDirectoryIfMissing True dir
      writeSource (dir </> "studio.html") page
      copyFile "studio/character.html" (dir </> "character.html")
      writeSource (dir </> "scene.js") (scene <> T.pack "\n;window.ItonamiScene = JSON.parse("
          <> T.pack (encode (Str (T.unpack packet))) <> T.pack ");\n")
