{-# LANGUAGE GADTs #-}

-- | Check typed record lookup, field order, and mapping with reflected dictionaries.
module Core.RecordSpec (spec) where

import Record (Record)
import Record qualified
import Test.Hspec qualified as Hspec
import Test.Hspec.QuickCheck qualified as QuickCheck
import Prelude (Bool (..), Int, Maybe (..), Show (..), String)


spec :: Hspec.Spec
spec = do
  Hspec.it "collapses an empty record to an empty list" do
    let empty = Record.empty :: Record.ContextRecord (Record.K Int) '[]
    Record.collapse empty `Hspec.shouldBe` []

  Hspec.it "reflects the constraint for an empty row" do
    let dictionaries = Record.empty :: Record.ContextRecord (Record.Dict Show) '[]
    renderWith dictionaries Record.empty `Hspec.shouldBe` []

  QuickCheck.prop "reads fields by their label across mixed value types" \(port :: Int) (enabled :: Bool) -> do
    let defaults = Record.insert #port (Record.I port) Record.empty
    let record = Record.insert #enabled (Record.I enabled) defaults
    (Record.unI (Record.get #port record), Record.unI (Record.get #enabled record))
      `Hspec.shouldBe` (port, enabled)
    Record.unI (Record.get #port defaults) `Hspec.shouldBe` port

  QuickCheck.prop "maps each field and keeps its label and type" \(port :: Int) (enabled :: Bool) -> do
    let defaults = Record.insert #port (Record.I port) Record.empty
    let record = Record.insert #enabled (Record.I enabled) defaults
    let mapped = Record.cmap (Record.Proxy @Show) (\value -> Just (Record.unI value)) record
    (Record.get #port mapped, Record.get #enabled mapped) `Hspec.shouldBe` (Just port, Just enabled)

  QuickCheck.prop "uses the right dictionary at each row position" \(port :: Int) (enabled :: Bool) -> do
    let defaults = Record.insert #port (Record.I port) Record.empty
    let record = Record.insert #enabled (Record.I enabled) defaults
    let portDictionary = Record.insert #port Record.Dict Record.empty
    let dictionaries = Record.insert #enabled Record.Dict portDictionary
    renderWith dictionaries record `Hspec.shouldBe` [("enabled", show enabled), ("port", show port)]

  QuickCheck.prop "collapses constant fields in row order" \(first :: Int) (second :: Int) (third :: Int) -> do
    let earliest = Record.insert #first (Record.K first :: Record.K Int Int) Record.empty
    let previous = Record.insert #second (Record.K second :: Record.K Int Bool) earliest
    let record = Record.insert #third (Record.K third :: Record.K Int String) previous
    Record.collapse record `Hspec.shouldBe` [third, second, first]


renderWith :: Record.ContextRecord (Record.Dict Show) row -> Record row -> [(String, String)]
renderWith dictionaries record = case Record.reflectAllFields dictionaries of
  Record.Reflected -> do
    let rendered = Record.cmap (Record.Proxy @Show) (\value -> Record.K (show (Record.unI value))) record
    Record.toList rendered
