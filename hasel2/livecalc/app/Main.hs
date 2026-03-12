module Main where

import LiveMix
import System.Environment (getArgs)
import System.IO (writeFile)

main :: IO ()
main = do
  args <- getArgs
  let inputPath = case args of
        (path : _) -> path
        [] -> defaultInputPath
      outputPath = case args of
        (_ : out : _) -> out
        _ -> "..\\artifacts\\live_mix_report.md"
  content <- readFile inputPath
  let points = parsePoints content
      metrics = computeMetrics points
      report = renderReport inputPath points metrics
  putStr report
  writeFile outputPath report
