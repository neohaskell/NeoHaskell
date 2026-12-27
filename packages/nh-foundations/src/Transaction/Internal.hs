-- | Wrap STM actions for the owning concurrency modules.
--
-- AtomicVar and ConcurrentMap use this hidden representation to compose their
-- updates before one transaction commits.
module Transaction.Internal (
  Transaction (..),
) where

import Control.Concurrent.STM (STM)
import Prelude qualified


newtype Transaction value = Transaction (STM value)
  deriving (Prelude.Functor, Prelude.Applicative, Prelude.Monad)
