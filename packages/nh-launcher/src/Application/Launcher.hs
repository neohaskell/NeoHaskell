-- | Start an application from its executable entry point.
module Application.Launcher (run) where

import Application (Application)
import Application qualified
import Core
import Service.Application qualified as RuntimeApplication


-- | Report declaration errors before acquiring any application resources.
run :: Application -> Task Text Unit
run app = RuntimeApplication.runValidated (Application.assemble app)
