-- | Exercise the query-store-postgres implementation against its shared conformance tests.
module Main (main) where

import Core
import Test.Hspec qualified as Hspec
import Test.Postgres (withPostgres)
import Service.QueryObjectStore.PostgresSpec qualified as PostgresSpec


main :: IO ()
main = withPostgres (PostgresSpec.spec .> Hspec.hspec)
