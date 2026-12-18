-- | Keep runtime configuration out of domain declarations.
module Service.EventModel.Compile.UndeclaredApplicationConfiguration where

import Application qualified
import Service.EventModel qualified as EventModel
import Testbed.Config (TestbedConfig)


invalid :: EventModel.EventModelAction
invalid = Application.withConfig @TestbedConfig
