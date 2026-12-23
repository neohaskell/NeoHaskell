#!/usr/bin/env python3
"""Compile a 50-command service and dispatch through every registered handler."""

import argparse
import json
from pathlib import Path
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parents[2]
COMMANDS = [f"CreateCart{number:02d}" for number in range(1, 51)]


def command_module(name):
    return f"""-- | Use '{name}' to create a cart with its command name as owner.
module {name} ({name}(..)) where

import Core
import Decider qualified
import Service.Auth (RequestContext)
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Internal (InternalTransport)
import Testbed.Cart.Core

data {name} = {name} {{cartId :: Uuid}}

type instance EntityOf {name} = CartEntity
type instance TransportsOf {name} = '[InternalTransport]

getEntityId :: {name} -> Maybe Uuid
getEntityId value = Just value.cartId

decide :: {name} -> Maybe CartEntity -> RequestContext -> Decision CartEvent
decide value _ _ = Decider.acceptNew [CartCreated value.cartId "{name}"]

command ''{name}
"""


def main_module():
    imports = "\n".join(f"import {name} ({name}(..))" for name in COMMANDS)
    slices = "\n".join(
        f'        EventModel.slice "{name}" do\n'
        f"          EventModel.entity @CartEntity do\n"
        f"            EventModel.command @{name} do\n"
        f"              EventModel.produces @CartCreatedPayload"
        for name in COMMANDS
    )
    fields = "\n".join(f"          |> Service.command @{name}" for name in COMMANDS)
    dispatches = "\n".join(
        f'  check "{name}" (\\key -> Integration.makeCommandPayload ({name} key))'
        for name in COMMANDS
    )
    return f"""-- | Run the compiled Event Model and check the state each command stores.
module Main (main) where

import Application qualified
import Core
import Integration qualified
import Map qualified
import Service qualified
import Service.Application qualified as RuntimeApplication
import Service.EntityFetcher.Core qualified as EntityFetcherCore
import Service.Event.EntityName (EntityName(..))
import Service.Event.StreamId qualified as StreamId
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Service.EventStore.Core qualified as EventStoreCore
import Service.EventStore.InMemory qualified as InMemory
import Service.Integration.Dispatcher qualified as Dispatcher
import Task qualified
import Testbed.Cart.Core
import Uuid qualified
{imports}

model :: EventModel
model = EventModel.eventModel do
  EventModel.appName "Record compilation"
  EventModel.features do
    EventModel.feature "Carts" do
      EventModel.chapter "Creation" do
{slices}

main :: IO ()
main = Task.runOrPanic run

run :: Task Text ()
run = do
  runtime <- case Application.assemble (Application.fromEventModel model) of
    Ok value -> Task.yield value
    Err problem -> Task.throw problem
  Task.unless (RuntimeApplication.serviceRunnerCount runtime == 50) do
    Task.throw "Expected fifty Event Model runners"
  let runner = Service.new
{fields}
          |> Service.toServiceRunner
  store <- InMemory.new |> Task.mapError toText
  (_, _, handlers) <- runner.getEndpointsByTransport store Map.empty
  Task.unless (Map.length handlers == 50) do
    Task.throw "Expected fifty handlers in the service record"
  fetcher <- EntityFetcherCore.new (EventStoreCore.castEventStore @CartEvent store)
    (initialStateImpl @CartEntity) (updateImpl @CartEntity) |> Task.mapError toText
  let check owner payload = do
        key <- Uuid.generate
        Dispatcher.dispatchCommandWithSource handlers Nothing (payload key)
        result <- fetcher.fetch (EntityName "CartEntity") (StreamId.toStreamId key) |> Task.mapError toText
        case result of
          EntityFetcherCore.EntityFound value | value.state.ownerId == owner -> Task.yield ()
          _ -> Task.throw owner
{dispatches}
"""


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--optimization", choices=["0", "1"], default="0")
    parser.add_argument("--builddir", default="dist-newstyle")
    parser.add_argument("--project-file", default="cabal.project")
    parser.add_argument("--repo", type=Path, default=ROOT)
    args = parser.parse_args()
    root = args.repo.resolve()
    # Use the same language defaults as the consumer component under test.
    cabal_file = (root / "testbed/nhtestbed.cabal").read_text()
    extensions = cabal_file.split("  default-extensions:\n", 1)[1].split("\n\n", 1)[0].split()
    plan = json.loads((root / args.builddir / "cache/plan.json").read_text())
    libraries = {unit["pkg-name"]: unit["id"] for unit in plan["install-plan"]
                 if unit.get("component-name") == "lib" and unit.get("style") == "local"}
    with tempfile.TemporaryDirectory(prefix="record-compile-") as temp:
        fixture = Path(temp)
        for name in COMMANDS:
            (fixture / f"{name}.hs").write_text(command_module(name))
        (fixture / "Main.hs").write_text(main_module())
        binary = fixture / "dispatch"
        subprocess.run(
            ["cabal", "exec", f"--builddir={args.builddir}", f"--project-file={args.project_file}",
             "--", "/usr/bin/time", "-l" if sys.platform == "darwin" else "-v", "ghc", "--make",
             "-XGHC2021", "-XNoImplicitPrelude", *(f"-X{item}" for item in extensions), "-Wall", "-Werror", "-Wno-orphans",
             "-Wno-name-shadowing",
             "-package-id", libraries["nhcore"], "-package-id", libraries["nhtestbed"], f"-O{args.optimization}",
             "-ddump-timings", "+RTS", "-s", "-RTS", f"-i{fixture}", "-outputdir", str(fixture),
             str(fixture / "Main.hs"), "-o", str(binary)],
            cwd=root, check=True,
        )
        subprocess.run([binary], cwd=root, check=True)
        print("Verified 50 Event Model slices and 50 dispatched cart owners.")


if __name__ == "__main__":
    main()
