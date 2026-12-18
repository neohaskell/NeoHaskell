-- | Run the audio extraction integration suite with Hspec.
module Main (main) where

import IO (IO)
import Integration.Video.ExtractAudioSpec qualified as ExtractAudioSpec
import Test.Hspec (describe, hspec)


main :: IO ()
main = hspec (describe "Integration.Video.ExtractAudio" ExtractAudioSpec.spec)
