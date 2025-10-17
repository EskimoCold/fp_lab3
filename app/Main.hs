module Main (main) where

import CLI (parseOptions)
import StreamLoop (runStreaming)

main :: IO ()
main = do
  opts <- parseOptions
  runStreaming opts

