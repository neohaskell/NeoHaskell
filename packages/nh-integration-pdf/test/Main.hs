-- | The extraction tests re-execute this binary as pdftotext and pdfinfo.
-- Handle their command-line protocols before Hspec parses its own options.
module Main (main) where

import IO (IO)
import PdfExtractionSpec qualified
import Prelude qualified as GhcPrelude
import System.Environment qualified as GhcEnvironment
import Text qualified
import Test.Hspec qualified as Hspec


main :: IO ()
main = do
  arguments <- GhcEnvironment.getArgs
  case arguments of
    ["-layout", "-enc", "UTF-8", _, "-"] ->
      GhcPrelude.putStrLn "Text from configured pdftotext"
    [input] | Text.endsWith ".pdf" (Text.fromLinkedList input) ->
      GhcPrelude.putStrLn "Pages: 7\nTitle: Title from configured pdfinfo"
    _ -> Hspec.hspec (Hspec.beforeAll GhcEnvironment.getExecutablePath PdfExtractionSpec.spec)
