import Control.Monad (forM_)
import Data.List.Split (splitOn)
import Data.Maybe (fromMaybe)
import System.IO (readFile')
import Test.Hspec
import Text.Printf (printf)

import AllDays (allDays)

-- | Checks every solved day against assets/expected-responses.txt.
-- Each line is `day,part1,part2`; lines starting with # are ignored.
main :: IO ()
main = do
  expected <- readExpected
  hspec $
    forM_ allDays $ \(day, parts) ->
      describe (printf "Day %02d" day) $
        forM_ (zip3 [1 :: Int ..] parts (fromMaybe [] (lookup day expected))) $
          \(part, fn, answer) ->
            it (printf "part %d" part) $
              (fn <$> readFile' (printf "assets/day%02d-input.txt" day))
                `shouldReturn` answer

readExpected :: IO [(Int, [Int])]
readExpected = do
  contents <- readFile' "assets/expected-responses.txt"
  pure
    [ (day, answers)
    | line <- lines contents
    , not (null line), take 1 line /= "#"
    , let day : answers = map read (splitOn "," line)
    ]
