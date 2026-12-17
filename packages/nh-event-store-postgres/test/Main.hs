-- | Exercise the event-store-postgres implementation against its shared conformance tests.
module Main (main) where

import Core
import Test.Hspec qualified as Hspec
import Test.Postgres (withPostgres)
import Service.EventStore.PostgresSpec qualified as Backend


main :: IO ()
main = withPostgres (Backend.spec .> Hspec.hspec)
