module Starter.Counter.Events.CounterCreated (CounterCreated (..)) where

import Derive


data CounterCreated = CounterCreated
  { entityId :: Uuid
  , label :: Text
  }


derive ''CounterCreated eventPayload
