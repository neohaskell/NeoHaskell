module Main where

import Basics ((|>))
import App (appEventModel)
import Service.EventModel.Launcher qualified as EventModel
import Task qualified


main :: IO ()
main = appEventModel |> EventModel.run |> Task.runOrPanic
