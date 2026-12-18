module Main where

import Basics ((|>))
import App (application)
import Application.Launcher qualified as Launcher
import Task qualified


main :: IO ()
main = application |> Launcher.run |> Task.runOrPanic
