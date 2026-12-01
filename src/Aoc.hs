module Aoc (readInputFile, readSampleFile) where
import System.IO (readFile')

readInputFile :: Int -> IO String
readInputFile n = readFile' ("./assets/day" ++ number n ++ "-input.txt")
  where
  number n
    | n > 9 = show n
    | otherwise = '0' : show n

readSampleFile :: Int -> IO String
readSampleFile n = readFile' ("./assets/day" ++ number n ++ "-sample.txt")
  where
  number n
    | n > 9 = show n
    | otherwise = '0' : show n
