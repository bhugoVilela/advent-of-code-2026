module AllDays (allDays) where

import qualified Day01
import qualified Day01BaseOnly
import Control.Arrow ((>>>))

-- | Each solved day and its parts. Add a line here when you start a new day.
allDays :: [(Int, [String -> Int])]
allDays =
  [ (1, [Day01.parse >>> Day01.part1, Day01.parse >>> Day01.part2])
  , (1, [Day01BaseOnly.part1, Day01BaseOnly.part2])
  ]
