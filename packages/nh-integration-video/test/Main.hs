module Main (main) where

import IO (IO)
import Integration.Video.ExtractAudioSpec qualified as ExtractAudioSpec
import Test.Hspec (hspec)


main :: IO ()
main = hspec ExtractAudioSpec.spec
