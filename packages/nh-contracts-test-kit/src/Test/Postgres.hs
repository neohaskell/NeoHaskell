-- | Run a store suite against a fresh PostgreSQL cluster on a private Unix socket.
module Test.Postgres (withPostgres, withPostgresSpec) where

import Data.String (fromString)
import Directory qualified
import Prelude
import System.Posix.Temp (mkdtemp)
import System.Process (callProcess)
import Task (Task)
import Task qualified
import Test.Hspec qualified as Hspec
import Text (Text, fromLinkedList)
import Var qualified


withPostgres :: (Text -> IO ()) -> IO ()
withPostgres run = Task.runNoErrors do
  Task.withCancellationDeferred \restore -> do
    folder <- Task.fromIO (mkdtemp "/tmp/nh-postgres-XXXXXX")
    let removeFolder =
          Task.recover
            (\err -> Task.fromIO (fail ("Failed to remove PostgreSQL test folder " ++ folder ++ ": " ++ show err)))
            (Directory.removeRecursive (fromString folder))
    Task.finally removeFolder (restore (runWithCluster folder run))


-- | Share one cluster across a spec whose test factories read the socket in a 'Task'.
withPostgresSpec :: (Task Text Text -> Hspec.Spec) -> Hspec.Spec
withPostgresSpec buildSpec = do
  activeSocket <- Hspec.runIO (Task.runNoErrors (Var.new Nothing))
  let withSocket run =
        withPostgres \socket ->
          Task.runNoErrors do
            Task.withCancellationDeferred \restore -> do
              Var.set (Just socket) activeSocket
              Task.finally (Var.set Nothing activeSocket) (restore (Task.fromIO run))
  let getSocket = do
        current <- Var.get activeSocket
        case current of
          Just socket -> Task.yield socket
          Nothing -> Task.throw (fromString "PostgreSQL test cluster is not active")
  Hspec.aroundAll_ withSocket (buildSpec getSocket)


runWithCluster :: FilePath -> (Text -> IO ()) -> Task err ()
runWithCluster folder run = do
  let cluster = folder ++ "/data"
      password = folder ++ "/password"
      control args = Task.fromIO (callProcess "pg_ctl" (["-D", cluster, "-w"] ++ args))
  Task.fromIO (writeFile password "neohaskell\n")
  Task.fromIO (callProcess "initdb" ["-D", cluster, "-U", "neohaskell", "--auth-local=scram-sha-256", "--auth-host=reject", "--pwfile=" ++ password, "--no-locale", "-E", "UTF8"])
  Task.withCancellationDeferred \restore -> do
    control ["-l", folder ++ "/postgres.log", "-o", "-c listen_addresses= -k " ++ folder ++ " -p 5432", "start"]
    Task.finally (control ["-m", "fast", "stop"]) (restore do
      action <- Task.evaluate (run (fromLinkedList folder))
      Task.fromIO action)
