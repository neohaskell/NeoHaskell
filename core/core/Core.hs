-- | Language vocabulary and derivation helpers for NeoHaskell projects.
--
-- >>> (3 :: Int) |> identity
-- 3
module Core (
  derive,
  module Core.Prelude,
) where

import Core.Prelude
import Derive (derive)
