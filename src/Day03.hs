{-
---
title: "Advent of Code 2026 day 3"
description: "Solving day 3 in Haskell"
pubDate: 2026-12-03
tags: [Haskell, Advent of Code]
---
-}

{-
 Day 3 is here! Here's the gist of the problem:

 Given a 2D grid with trees and empty spaces, count how many squares can be formed
 with a tree on each corner.

 ![A 4 by 4 grid with a tree in each corner and four trees in the middle. The corner trees form a big square, and the middle four form a small one: 2 squares.](./day-03-squares.svg)
-}

{-
 Here's the list of goodies we're going to need today.
-}
module Day03 where
import Linear.V2
import qualified Data.HashSet as Set
import Data.HashSet (HashSet)
import Control.Arrow ((>>>))
import Data.Function ((&))

{-
 The algorithm to solve this problem is pretty simple:

 1. Pick a tree: it's going to be a potential top-left corner.
 2. Pick another tree: it's going to be a potential top-right corner.
 3. Compute where the bottom-left and bottom-right corners are.
 4. Check if there are trees there.
-}

{-
 We model the input.

 I chose to keep both a grid and a hashset of tree positions. The grid's rows let us walk
 the trees in order, and the set makes checking a corner a quick lookup.
-}

type Position = V2 Int

data Input = Input {
  grid :: ![[Position]],
  set :: !(HashSet Position)
  } deriving Show

{-
 And a function to parse it
-}

parse :: String -> Input
parse input =
  let grid = [ line
             | (lineStr, lineIx) <- zip (lines input) [0..]
             , let line = [ pos
                          | (char, charIx) <- zip lineStr [0..]
                          , char == '#'
                          , let pos = V2 charIx lineIx
                          ]
             ] & filter (not . null)
      set = Set.fromList $ concat grid
   in Input grid set


{-
 Finally, we're ready to count the number of squares.
-}
{-
 `countSquaresIn` takes some trees and tests each one as the top-left corner of a square,
 trying every tree after it as the top-right corner.
-}

countSquaresIn :: HashSet Position -> [Position] -> Int
countSquaresIn _ [] = 0
countSquaresIn set (a:rest) = length (filter (isSquare set a) rest) + countSquaresIn set rest

{-
 In part 1 the top edge is flat, so both top corners are on the same line.
 We count the squares on each line on its own and add them up.
-}

countSquares :: Input -> Int
countSquares (Input grid set) = grid & map (countSquaresIn set) & sum

{-
  `isSquare` is given a top-left and top-right corner and all it has to do is calculate where
  the bottom-left and bottom-right corners are, and check if there are trees at those positions.

  `bottomLeft` is the top edge turned a quarter turn: `(-dy, dx)` from `a`.
  In part 1 `dy` is always 0, so that's just `dx` straight down.
  -}
isSquare :: HashSet Position -> Position -> Position -> Bool
isSquare set a@(V2 ax ay) b@(V2 bx by) =
  let diff@(V2 dx dy) = b - a
      bottomLeft = V2 (ax - dy) (ay + dx)
      bottomRight = bottomLeft + diff
   in ax < bx && ay <= by && bottomLeft `Set.member` set && bottomRight `Set.member` set

{-
 That's it.
-}
part1 :: String -> Int
part1 = parse >>> countSquares

{-
 ## Part 2

 Part 2 raises the stakes: now rotated squares count too.

 ![A tilted square with corners a, b, bottomLeft and bottomRight. From a, b is dx = 3 across and dy = 1 down. bottomLeft is the same two lengths turned: dy = 1 back and dx = 3 down.](./day-03-rotated.svg)
-}


{-
 The algorithm is exactly the same as before, with one small difference:
 when we pick the top-right corner we can't limit ourselves to the same line.
 So instead of counting line by line, we hand `countSquaresIn` all the trees at once.

 Here we even reuse `isSquare` from above. Every square, however it's tilted, has exactly
 one edge that goes right and doesn't go up. `isSquare` only accepts that edge, so each
 square is counted once, and we only need to check each pair of trees in one order.
-}
countRotatedSquares :: Input -> Int
countRotatedSquares (Input grid set) = countSquaresIn set (concat grid)


{-
 And that's day 3.
-}
part2 :: String -> Int
part2 = parse >>> countRotatedSquares
