-- | Generate arrays for property tests from arbitrary lists.
module Test.Array () where

import Array (Array, fromLinkedList)
import Basics
import Test.QuickCheck qualified as QuickCheck


instance (QuickCheck.Arbitrary a) => QuickCheck.Arbitrary (Array a) where
  arbitrary = do
    list <- QuickCheck.arbitrary
    pure (fromLinkedList list)
