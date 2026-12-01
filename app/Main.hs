module Main (main) where

import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [day, part] -> putStrLn $ "Day: " ++ day ++ " Part: " ++ part
    _ -> putStrLn "Usage: aoc26 <day> <part>"
