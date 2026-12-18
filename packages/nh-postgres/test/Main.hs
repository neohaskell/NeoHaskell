module Main (main) where

import ConnectionConfigSpec qualified
import Foundation.Prelude
import Test.Hspec qualified as Hspec


main :: IO ()
main = Hspec.hspec ConnectionConfigSpec.spec
