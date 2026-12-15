-- | Reject registering the same command label twice in one service.
module Service.EventModel.Compile.DuplicateCommandName where

import Basics
import Service.ServiceDefinition qualified as Service
import Testbed.Cart.Commands.AddItem (AddItem)


invalid :: Service.ServiceRunner
invalid =
  Service.new
    |> Service.command @AddItem
    |> Service.command @AddItem
    |> Service.toServiceRunner
