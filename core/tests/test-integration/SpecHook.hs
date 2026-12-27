-- | Flush the logger after this suite runs its specifications.
module SpecHook (hook) where

import Basics (Unit)
import Log qualified
import Test (Spec)
import Test qualified


hook :: Spec Unit -> Spec Unit
hook = Test.afterAll Log.finish
