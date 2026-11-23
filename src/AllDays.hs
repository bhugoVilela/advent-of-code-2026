module AllDays (allDays) where

import qualified Day01

-- | Each solved day and its parts. Add a line here when you start a new day.
allDays :: [(Int, [String -> Int])]
allDays =
  [ (1, [Day01.part1, Day01.part2])
  ]
