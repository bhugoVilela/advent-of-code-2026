{-
---
title: "Advent of Code 2026 day 4"
description: "Solving day 4 in Haskell, plus a bonus monoidal solution"
pubDate: 2026-12-04
tags: [Haskell, Advent of Code]
---
-}

{-
 Welcome to day 4 of advent of code, isn't it great?
-}

{-
 Today's puzzle is about barcodes. Not the black and white kind: these are
 stripes of colour, and there are six colours to choose from:
 red (`r`), orange (`o`), yellow (`y`), green (`g`), blue (`b`) and violet (`v`).

 Some stripes have faded, and we can't tell what colour they were. Those are
 written `?`, and they could be any colour.

 Our input is a list of barcodes, one per line:

 ```
 rgbrgbrgbr
 ?rv
 o??v???y
 ??bg?v??
 ??b?????
 ???
 ```

 Every barcode is a short block of colours printed over and over, and cut off
 wherever the barcode ends (so the last copy may be incomplete). For each
 barcode we need the length of the shortest block that could have printed it,
 and the answer is the sum of those lengths.

 ![Two barcodes drawn as coloured stripes. rgbrgbrgbr splits into rgb, rgb, rgb and a leftover r, so the answer is 3. o??v???y splits into o??v? and ??y, which fit the block o?yv?, so the answer is 5.](./day-04-barcodes.svg)

 `rgbrgbrgbr` is easy: it's `rgb` three times, plus one more `r` before it
 gets cut off. So its answer is 3.

 The faded stripes make `o??v???y` more interesting. Its shortest block is
 `o?yv?`: the first copy gives us `o`, `v` and two unknowns, the second copy
 (cut short after 3 stripes) tells us the third stripe is `y`, and the last
 stripe of the block is never seen at all. So its answer is 5.

 The full list works out to 3, 2, 5, 4, 1 and 1, for a total of 16.
-}

{-# LANGUAGE LambdaCase #-}
module Day04 where
import Data.List.Split (chunksOf)
import Data.Maybe (fromJust)
import Data.Functor (($>))
import Control.Applicative (asum)
import Control.Arrow ((>>>))
import Control.Monad (join)
import Data.Function ((&))

{-
 As always, we start with the data types: one constructor per colour,
 plus `Any` for a faded stripe.
-}

data Color = Red | Orange | Yellow | Green | Blue | Violet | Any
          deriving (Eq, Show)

{-
 Plus a function to parse a barcode.
-}

parse :: String -> [Color]
parse = map $ \case
  'r' -> Red
  'o' -> Orange
  'y' -> Yellow
  'g' -> Green
  'b' -> Blue
  'v' -> Violet
  '?' -> Any
  _   -> error "invalid input"

{-
 Alright, let's make a game plan.

 If a barcode repeats a block of size `n`, then cutting it into chunks of `n`
 stripes gives us the same block over and over. The easiest way to see that is
 to stack the chunks on top of each other, so that each column holds every
 stripe that has to be the same colour.

 Here's `rgbrgbrgbr` cut into chunks of 2 and of 3:

 ![rgbrgbrgbr cut into rows of 2 and of 3 and stacked. With rows of 2 the columns mix red, blue and green, so size 2 fails. With rows of 3 every column holds a single colour, so size 3 works.](./day-04-stack-rgb.svg)

 With chunks of 2 the columns are a mess, so 2 can't be the answer. With
 chunks of 3 every column is a single colour, and the last, shorter chunk
 just has to agree with the start of the block.

 Faded stripes don't change the idea, they only relax it: a `?` fits any
 column. Here's `o??v???y` cut into chunks of 4 and of 5:

 ![o??v???y cut into rows of 4 and of 5 and stacked. With rows of 4 the last column holds both v and y, so size 4 fails. With rows of 5 each column has at most one real colour, and keeping it gives the pattern o?yv?.](./day-04-stack-wildcards.svg)

 With chunks of 4 the last column has both `v` and `y`, which can't both be
 right. With chunks of 5 each column has at most one real colour, and if we
 keep that colour (or `?` if there's none) we get the block `o?yv?`.

 So here's the plan: try chunk sizes from 1 up to the length of the barcode,
 and return the first one that works. To check a size, we merge the chunks
 into one block, left to right, a pair of stripes at a time:
 1. if both stripes are the same colour, keep it
 2. if one of them is `?`, keep the other one
 3. otherwise the colours clash, and this size doesn't work
-}

{-
 `match` merges two chunks, following those three rules stripe by stripe.
 A few details:
 1. It returns a `Maybe [Color]`, where `Nothing` means the chunks clash.
 2. It prepends each stripe to `acc`, so it reverses `acc` at the end.
 3. When one chunk runs out (that only happens with the short last chunk),
    the rest of the other chunk is copied over as is, so the merged block
    keeps its full size. The main solution would work without this, but the
    bonus section below needs it.
-}

match :: [Color] -> [Color] -> Maybe [Color]
match = go []
  where
  go acc (x:xs) (y:ys) = case (x, y) of
    (Any, y) -> go (y:acc) xs ys
    (x, Any) -> go (x:acc) xs ys
    (x, y) | x /= y -> Nothing
    (x, y) | x == y -> go (x:acc) xs ys
  go acc [] ys = Just $ reverse acc ++ ys
  go acc xs [] = Just $ reverse acc ++ xs

{-
 `matchAll` folds `match` over every chunk of a barcode, merging the first
 two, then the result with the third, and so on. One clash anywhere and the
 whole thing is `Nothing`. An empty list of chunks merges into an empty block.
-}
matchAll :: [[Color]] -> Maybe [Color]
matchAll [] = Just []
matchAll [x] = Just x
matchAll (x:y:xs) = do
  z <- match x y
  matchAll (z:xs)

{-
 `solve` puts it all together for one barcode:
 1. `matchChunks n` cuts the barcode into chunks of `n` and merges them.
    We only care whether that worked, so `$>` swaps the merged block for `n`.
 2. `allPatterns` is `matchChunks` for every size from 1 to the length of the
    barcode. That looks expensive, but Haskell is lazy: none of it is
    computed yet.
 3. `asum` returns the first `Just` in the list, and never computes the
    sizes after it.
 4. `fromJust` unwraps it. That's safe because a size always works: at worst
    it's the whole barcode, which is a single chunk.
-}
solve :: [Color] -> Int
solve colors = fromJust $ asum allPatterns
  where
  matchChunks n = matchAll (chunksOf n colors) $> n
  allPatterns = matchChunks <$> [1..(length colors)]


{-
 Et voilà: split the input into barcodes, skip any blank lines, solve each
 one, and sum.
-}
part1 :: String -> Int
part1 = lines >>> filter (not . null) >>> map (parse >>> solve) >>> sum

{-
 ## Part 2

 In part 2 we find out that the list of barcodes was really one long barcode,
 wrapped over several lines. Thankfully our solution doesn't care how long a
 barcode is.
-}

{-
 All we have to do is remove the newlines and solve the whole thing as one
 barcode.
-}

part2 :: String -> Int
part2 = filter (/= '\n') >>> parse >>> solve

{-
## Bonus: a monoidal solution

If you know your Haskell well, you may have noticed that `match` looks a lot
like a monoid: it combines two chunks into one, and it doesn't matter how we
group the merges. Let's make that official with a `Chunk` type.
-}

{-
 Our `Chunk` type is just a wrapper so we can make it a `Monoid`.
 - `Chunk Nothing` is a chunk with a clash in it
 - `Chunk (Just colors)` is a valid chunk
-}

newtype Chunk = Chunk { unchunk :: Maybe [Color] }

{-
 `<>` is just `match`, with a little ceremony to convert back into a chunk.
 We run `match` on `a` and `b` (using `Maybe`'s applicative instance), `join`
 the resulting `Maybe (Maybe [Color])` into a `Maybe [Color]`, and wrap it
 back into a chunk.
-}

instance Semigroup Chunk where
  (Chunk a) <> (Chunk b) = Chunk $ join (match <$> a <*> b)
    
{-
 Next up is `mempty`, which has to leave any chunk unchanged:
 - `mempty <> a == a`
 - `a <> mempty == a`

 You might expect it to be `Chunk Nothing`, but that does the opposite: it
 swallows whatever it's combined with. Instead, `mempty` is the empty chunk.
 It has no stripes to clash with, so `match` just copies the other chunk over.
-}

instance Monoid Chunk where
  mempty = Chunk $ Just []

{-
 And now we get to reap the benefits of our monoid!
 Merging all the chunks is a simple `foldMap`.
-}

matchAllM :: [[Color]] -> Chunk
matchAllM = foldMap (Chunk . Just)

{-
 The final `solveM` function is very similar to `solve`, I just rewrote
 it in my preferred "and then" style.
-}

solveM :: [Color] -> Int
solveM barcode = [1..(length barcode)] & map mergeChunksOf & asum & fromJust 
  where
  mergeChunksOf n = (matchAllM (chunksOf n barcode) & unchunk) $> n
