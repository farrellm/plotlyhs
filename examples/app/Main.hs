-- | Writes the gallery of examples, by default to @docs/index.html@ (run
-- from the repository's root). The test suite checks that the committed
-- page is current.
module Main (main) where

import Data.ByteString qualified as BS
import Data.Text.Encoding (encodeUtf8)
import Gallery (galleryHtml)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  path <- case args of
    [] -> pure "docs/index.html"
    [p] -> pure p
    _ -> die "usage: plotlyhs-examples [OUTPUT.html]"
  BS.writeFile path (encodeUtf8 galleryHtml)
