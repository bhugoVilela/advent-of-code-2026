{-
---
title: "Advent of Code 2026 day 6"
description: "Solving day 6 in Haskell"
pubDate: 2026-12-06
tags: [Haskell, Advent of Code]
---
-}

{-
 ## Welcome
 To day 6 of AoC! Those who know me know that today is a special day,
 and that I don't have a lot of time on my hands.

 I ended up rushing to a solution by the end of the day and... It isn't pretty...

 In today's problem we get a list of nodes and their connections.

## Part 1

The goal is to find the center of the grid.
-}
module Day06 where
import qualified Data.Map as Map
import Data.Map (Map)
import Control.Arrow (Arrow (second))
import qualified Text.Parsec as P
import Data.Functor ((<&>), ($>))
import Debug.Trace
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Function ((&))
import Control.Monad.State.Strict (State, evalState, gets, modify')
import System.IO (readFile')
import Linear.V2 (V2(V2))
import Data.List (transpose)

{-
 We define the Input type
-}
type Input = Map Int (Set Int)

{-
 And a parser. Since we wrote our own parser last time, today I felt
 fine using Parsec.
-}

type Parser a = P.Parsec String () a

parse :: String -> Input
parse = runParser (Map.fromList <$> P.endBy1 parseLine P.newline <* P.eof)
  where
  int :: Parser Int
  int = read <$> P.many1 P.digit
  parseLine :: Parser (Int, Set Int)
  parseLine = (,) <$> (int <* P.char '-') <*> (Set.fromList <$> P.sepBy1 int (P.char ','))
  runParser :: Parser a -> String -> a
  runParser p s = case P.runParser p () "" s of
    Left err -> traceShow err undefined
    Right a  -> a

{-
 ### Problem #1
 Each line `from-to1,to2,to3` lists a connection only once, from one side.
 So `to1` doesn't know it's connected to `from`, and some nodes never
 appear on the left at all, which makes our `Map.!` lookups crash.

 `expandMap` fixes that by adding the reverse of every connection
 (`to -> from`) and merging it with the original map. Afterwards every
 node is a key and knows all of its neighbours.
-}

expandMap :: Input -> Input
expandMap grid = Map.unionWith Set.union grid reversed
  where
  reversed = Map.fromListWith Set.union
    [ (to, Set.singleton from)
    | (from, tos) <- Map.toList grid
    , to <- Set.toList tos
    ]


{-
 Now let's think about the problem. We have a list of nodes that we know
 form a well-formed grid, so ideally we want an `Input -> [[Int]]` function.

 To get there, here's the algorithm I devised:
 1. pick a corner
 2. walk along the edge until you reach another corner (that's the first line)
 3. from the first corner, step to its other unvisited neighbour
 4. walk alongside the previous line (that forms the second line)
 5. repeat until a line starts with a corner (that's the bottom line)

 For that we'll need to know what `edges` and `corners` are, and we'll have
 to keep track of visited nodes as we traverse the graph.

-}

{-
 An edge is any node that connects to 3 other nodes
-}

isEdge :: Ord k => Map k (Set a) -> k -> Bool
isEdge grid n = Set.size (grid Map.! n) == 3

{-
 A corner connects to 2
-}

isCorner :: Ord k => Map k (Set a) -> k -> Bool
isCorner grid n = Set.size (grid Map.! n) == 2

{-
 We pick the first corner we find
-}

findStart :: Input -> Int
findStart grid = Map.keys grid & filter (isCorner grid) & head

{-
 To keep track of visited nodes we'll use the `State` monad.
 While we're at it we'll also give it the Input.
-}

type Visitor a = State (Input, Set Int) a

{-
 Next we define some utilities. They are effectively its API.

 `getGrid` - returns the grid
-}

getGrid :: Visitor Input
getGrid = gets fst

{-
 `getVisited` - the set of visited nodes
-}

getVisited :: Visitor (Set Int)
getVisited = gets snd

{-
 `nextUnvisited` - the set of all unvisited nodes adjacent to `n`
-}

nextUnvisited :: Int -> Visitor (Set Int)
nextUnvisited n = Set.difference <$> ((Map.! n) <$> getGrid) <*> getVisited

{-
 `visit` marks a node as visited.
-}

visit :: Int -> Visitor ()
visit = modify' . second . Set.insert

{-
 `visitMin` picks the smallest of some candidate nodes, visits it and returns it.
 We'll only ever call it when there's exactly one candidate, or when any of
 them will do.
-}

visitMin :: Set Int -> Visitor Int
visitMin candidates = visit n $> n
  where n = Set.findMin candidates

{-
 Let's start scaffolding our algorithm:

 1. we pick a corner
 2. get the first line
 3. and keep finding the next line until one starts with a corner
-}

toGrid :: Visitor [[Int]]
toGrid = do
  firstLine <- getGrid >>= findFirstLine . findStart
  (firstLine :) <$> remainingLines firstLine
  where
  remainingLines :: [Int] -> Visitor [[Int]]
  remainingLines line = do
    grid <- getGrid
    next <- findNextLine line
    if isCorner grid (head next)
      then pure [next]
      else (next :) <$> remainingLines next

{-
 To find the first line we start at the corner and keep stepping to an
 **unvisited edge or corner**. We stop when we reach a corner.

 From the starting corner either neighbour will do (that just decides which
 way the grid is oriented), and after that there's only ever one way to go.
-}

findFirstLine :: Int -> Visitor [Int]
findFirstLine corner = do
  visit corner
  (corner :) <$> walk corner
  where
  walk :: Int -> Visitor [Int]
  walk n = do
    grid <- getGrid
    let onBorder m = isEdge grid m || isCorner grid m
    next <- Set.filter onBorder <$> nextUnvisited n >>= visitMin
    if isCorner grid next
      then pure [next]
      else (next :) <$> walk next

{-
 The following lines use a different algorithm from the first line.
 We're given the line above us, and:
 1. the first node of our line is the only unvisited neighbour of the first node above
 2. each following node is the only unvisited node next to both the
    previous node and the node above it
 3. we continue until the line above us ends.

 Visiting each node as we go matters: without it, step 2 can pick a node
 from the line above, and the search never ends.
-}

findNextLine :: [Int] -> Visitor [Int]
findNextLine (above:rest) = do
  start <- nextUnvisited above >>= visitMin
  (start :) <$> continueLine start rest
  where
  continueLine :: Int -> [Int] -> Visitor [Int]
  continueLine _ [] = pure []
  continueLine prev (top:tops) = do
    next <- Set.intersection <$> nextUnvisited prev <*> nextUnvisited top >>= visitMin
    (next :) <$> continueLine next tops

{-
 Finally, we count the rows and columns of the grid and take the value in the middle.
-}

part1 :: IO ()
part1 = do
  input <- readFile' "./assets/day06-input.txt" <&> expandMap . parse
  let grid = evalState toGrid (input, Set.empty)
      rows = length grid
      cols = length (head grid)
  print $ grid !! (rows `div` 2) !! (cols `div` 2)

{-
 For part 2 we're given 2D coordinates for IDs 1, 2 and 3,
 and we're asked to find the coordinates of ID 2026.

 This means transforming our grid (rotations, translations, flips) until
 IDs 1, 2 and 3 match, and only then can we look up 2026.

 To achieve that we'll want a better representation.
-}

{-
 Our [[Int]] is very easy to rotate, but hard to translate.
 Using `V2 Int` coordinates will allow us to translate easily.
-}

grid2DToMap :: [[Int]] -> Map Int (V2 Int)
grid2DToMap grid = 
  [(n, pos)
  | (x, lines) <- zip [0..] grid
  , (y, n)  <- zip [0..] lines
  , let pos = V2 x y
  ] & Map.fromList

{-
 Rotate the original list clockwise (as it turns out, we won't need it).
-}

rotate :: [[Int]] -> [[Int]]
rotate = map reverse . transpose

{-
 Translate by a vector.
-}

translate :: V2 Int -> Map Int (V2 Int) -> Map Int (V2 Int)
translate delta = fmap (+ delta)

{-
 So here's how I solved part 2 by hand.
 1. `id2 - id1` is the offset between the two target positions
 2. `actual2 - actual1` is the same offset in our grid

 Before applying any transform I got this:
 ```
  target diff: V2 (-18) 29
  actual diff: V2 18 29
 ```

 Which is great: only the first coordinate is negated, so a single flip
 (reversing the rows) is enough. No rotations.

 After that, the translation needed is a simple `target - actual`.
 Once I had it, I translated the whole map and checked IDs 1, 2 and 3.
 They matched, so all that was left was to look up ID 2026.
-}

part2 :: IO ()
part2 = do
  input <- readFile' "./assets/day06-input.txt" <&> expandMap . parse

  let newGrid = evalState (grid2DToMap . originalTransform <$> toGrid) (input, Set.empty)
      originalTransform = reverse
      translation = id1 - actual1
      id1 = V2 47 30
      id2 = V2 29 59
      actual1 = newGrid Map.! 1
      actual2 = newGrid Map.! 2

  putStrLn $ "target diff: " ++ show (id2 - id1)
  putStrLn $ "actual diff: " ++ show (actual2 - actual1)

  let translated = translate translation newGrid
  putStrLn $ "id1': "  ++ show (translated Map.! 1)
  putStrLn $ "id2': "  ++ show (translated Map.! 2)
  putStrLn $ "id3': "  ++ show (translated Map.! 3)
  putStrLn $ "id2026:" ++ show (translated Map.! 2026)
