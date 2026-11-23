module Main (main) where

import Control.DeepSeq (force)
import Control.Monad (forM_)
import GHC.IO (evaluate)
import Options.Applicative
import System.CPUTime (getCPUTime)
import System.IO (readFile')
import Text.Printf (printf)

import AllDays (allDays)

data Args = Run { _day :: Maybe Int, _part :: Maybe Int }

argsParser :: Parser Args
argsParser =
  Run
  <$> optional (option auto (long "day" <> short 'd' <> help "Which day to run"))
  <*> optional (option auto (long "part" <> short 'p' <> help "Which part to run"))

opts :: ParserInfo Args
opts = info (argsParser <**> helper)
  (fullDesc <> progDesc "Advent of Code 2026 in Haskell")

main :: IO ()
main = do
  Run mDay mPart <- execParser opts
  let progs =
        [ (fn, day, part)
        | (day, parts) <- allDays
        , maybe True (== day) mDay
        , (part, fn) <- zip [1 :: Int ..] parts
        , maybe True (== part) mPart
        ]

  forM_ progs $ \(prog, day, part) -> do
    let file = inputFile day
    contents <- readFile' file
    t1 <- getCPUTime
    result <- evaluate $ force $ prog contents
    t2 <- getCPUTime
    let t :: Double
        t = fromIntegral (t2 - t1) * 1e-9
    printf "input: %s\n" file
    printf "Day%02d - Part%d: %d\n" day part result
    printf "Time: %.2fms\n" t
    printf "---------------\n"
  where
    inputFile :: Int -> String
    inputFile = printf "assets/day%02d-input.txt"
