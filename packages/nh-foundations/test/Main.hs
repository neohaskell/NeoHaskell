-- | Exercise ordering and terminal errors through the public Stream API.
module Main (main) where

import Basics
import Maybe (Maybe (..))
import Prelude (IO)
import Result (Result (..))
import Stream qualified
import System.Timeout qualified as Timeout
import Task qualified
import Test.Hspec qualified as Hspec


main :: IO ()
main = Hspec.hspec do
  Hspec.describe "Stream mapping" do
    Hspec.it "keeps input order and terminates after the final mapped item" do
      observed <- Timeout.timeout 2000000
        (Task.runOrPanic do
          source <- Stream.fromArray [4, 1, 4, 2 :: Int]
          mapped <- source |> Stream.mapStream (\value -> value + 10)
          Stream.toArray mapped)
      Hspec.shouldBe observed (Just [14, 11, 14, 12])

    Hspec.it "delivers preceding items before the original upstream error" do
      observed <- Timeout.timeout 2000000
        (Task.runNoErrors do
          source <- Stream.new @Int
          Stream.writeItem 4 source
          Stream.pushError "upstream disconnected" source
          mapped <- source |> Stream.mapStream (\value -> value + 10)
          first <- Stream.readNext mapped |> Task.asResult
          terminal <- Stream.readNext mapped |> Task.asResult
          Task.yield (first, terminal))
      Hspec.shouldBe observed (Just (Ok (Just 14), Err "upstream disconnected"))
