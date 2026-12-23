-- | Extract sound from a video file through the packaged application entry point.
module Main (main) where

import File qualified
import Foundation.Prelude
import Path qualified
import System.Environment qualified as Environment
import Task qualified
import VideoExtractor qualified


main :: IO ()
main = Task.runOrPanic do
  arguments <- Task.fromIO Environment.getArgs
  case arguments of
    [source, destination] -> do
      inputPath <- argumentPath source
      outputPath <- argumentPath destination
      video <- File.readBytes inputPath |> Task.mapError toText
      audio <- VideoExtractor.extractWav video
      File.writeBytes outputPath audio |> Task.mapError toText
    _ -> Task.throw "Usage: neo-video-runtime-fixture INPUT.mp4 OUTPUT.wav"


argumentPath :: LinkedList Char -> Task Text Path
argumentPath argument =
  case Path.fromLinkedList argument of
    Just resolved -> Task.yield resolved
    Nothing -> Task.throw "Invalid file path"
