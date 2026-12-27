-- | Reject registering the same command label twice in one service.
module Service.EventModel.Compile.DuplicateCommandName where

import Basics
import Service.ServiceDefinition qualified as ServiceDefinition
import Testbed.Cart.Commands.AddItem (AddItem)


invalid :: ServiceDefinition.ServiceRunner
invalid =
  ServiceDefinition.new
    |> ServiceDefinition.command @AddItem
    |> ServiceDefinition.command @AddItem
    |> ServiceDefinition.toServiceRunner
