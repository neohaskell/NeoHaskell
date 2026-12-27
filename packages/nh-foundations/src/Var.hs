module Var (Var, new, get, set, increment, decrement) where

import Basics
import Data.IORef (IORef)
import Data.IORef qualified as GhcIORef
import Task (Task)
import Task qualified


newtype Var value = Var (IORef value)


new :: value -> Task err (Var value)
new value = Task.fromIO do
  ref <- GhcIORef.newIORef value
  pure (Var ref)


get :: Var value -> Task err value
get (Var ref) =
  GhcIORef.readIORef ref
    |> Task.fromIO


set :: value -> Var value -> Task err Unit
set value (Var ref) =
  GhcIORef.writeIORef ref value
    |> Task.fromIO


increment ::
  (Num number) =>
  Var number -> Task err Unit
increment (Var ref) =
  GhcIORef.modifyIORef ref (+ 1)
    |> Task.fromIO


decrement ::
  (Num number) =>
  Var number -> Task err Unit
decrement (Var ref) =
  GhcIORef.modifyIORef ref (\n -> n - 1)
    |> Task.fromIO