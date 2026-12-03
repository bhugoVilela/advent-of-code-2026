{-
---
title: "Advent of Code 2026 day 2"
description: "Solving day 2 in Haskell"
pubDate: 2026-12-02
tags: [Haskell, Advent of Code]
---
-}

{-
 Alright, we're back for day 2, and today's problem raises the bar slightly. It can be summarized like this:
 there's an infinite repeating path "roygbv". A robot starts at "r" and is given a series of letters.
 At each letter it walks to the next matching letter on its path.

 Given a program like "oygr", count the total distance walked by the robot.
 For "oygr" that's 1 + 1 + 1 + 3 = 6.

 ![The six colors r o y g b v in a ring. The robot walks from r to o, o to y and y to g, one step each, then from g past b and v back round to r, three steps: 6 in total.](./day-02-path.svg)
 -}

{-# LANGUAGE LambdaCase #-}
module Day02 where
import Control.Arrow ((>>>))
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)

{-
 As always, I start by modeling the input.
-}

type Input = [Color]

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Ord, Bounded, Enum)

{-
  And writing a parse function.
-}

parse :: String -> [Color]
parse = mapMaybe (\case
  'r' -> Just Red
  'o' -> Just Orange
  'y' -> Just Yellow
  'g' -> Just Green
  'b' -> Just Blue
  'v' -> Just Violet
  _   -> Nothing
  )

{-
  Two small helpers: the length of the pattern, and a color's position in it,
  which `deriving Enum` gives us for free.
-}

patternLength :: Int
patternLength = 6

colorPos :: Color -> Int
colorPos = fromEnum

{-
 We'll need the distance between two colors. If `b` comes after `a`, it's the difference
 in their positions. Otherwise the robot has to go around once more, so we add a full cycle.

 That includes `a == b`: the robot never stays put, it walks a whole lap.
-}

distance :: Color -> Color -> Int
distance a b
  | a < b  = colorPos b - colorPos a
  | a >= b = (patternLength + colorPos b) - colorPos a

{-
 Finally, `totalDistance` folds over the program, starting at `Red` having walked `0`.
 At each step we move to the next color and add the distance walked.
-}

totalDistance :: [Color] -> Int
totalDistance = foldl' step (Red, 0) >>> snd
  where
  step (curr, dist) next = (next, dist + distance curr next)

{-
 And that's it! Pretty simple.
-}

part1 :: String -> Int
part1 = parse >>> totalDistance

{-
 ## Part 2
 In part 2 we reorder the program so the robot walks as far as possible.
-}


{-
 The plan is greedy: at each step, pick the color farthest from where the robot stands.

 Why does that work? Every step that wraps past red is worth a full lap, so we want as many
 wrapping steps as possible. Starting with the reds and then going down from violet gives us
 all but one.

 Here's the `oygr` program from earlier, unrolled into a straight line, as given and in greedy order:

 ![The path unrolled into a line. In the given order, oygr walks 1, 1, 1, then 3 back to r: 6 in total, wrapping once. In greedy order, rgyo walks 6 to the next r, 3 to g, 5 to y and 5 to o: 19 in total, wrapping three times out of four.](./day-02-part2.svg)

-}

{-
 But first, we need a way to keep track of how many of each color we have at our disposal.
-}

frequencies :: [Color] -> [(Color, Int)]
frequencies = Map.toList . foldl' insert Map.empty
  where
  insert acc n = Map.insertWith (+) n 1 acc

{-
 Now let's write the sorting algorithm.

 We start at `Red` and with all `frequencies` available
-}

sortProgram :: [Color] -> [Color]
sortProgram program = step Red (frequencies program)
  where
{-
 At each step we take the farthest color and use up every copy of it,
 then carry on from that color.

 > The farthest color from any color is itself (a full lap),
 > which is why all copies go out in a row.
 -}
  step color freqs = case getFarthestColor freqs color of
    ((color, count) : rest) -> replicate count color ++ step color rest
    [] -> []

{-
 `getFarthestColor` finds the farthest color in the list and moves it to the head.

 It walks along the list with an accumulator. At every step it keeps the farthest
 color so far at the top of the accumulator.
-}

getFarthestColor :: [(Color, Int)] -> Color -> [(Color, Int)]
getFarthestColor freqs color = go [] freqs
  where
  go [] [] = []
  go acc [] = acc
  go [] (x:xs) = go [x] xs
  go (max:rest) (x:xs)
    | distance color (fst x) > distance color (fst max) = go (x:max:rest) xs
    | otherwise = go (max:x:rest) xs

{-
 Et voilà!
-}

part2 :: String -> Int
part2 = parse >>> sortProgram >>> totalDistance 
