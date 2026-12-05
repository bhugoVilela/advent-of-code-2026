{-
---
title: "Advent of Code 2026 day 5"
description: "Solving day 5 in Haskell"
pubDate: 2026-12-05
tags: [Haskell, Advent of Code]
---
-}

{-
 Welcome to day 5 of Advent of Code!

 Today's part 1 is very simple, and part 2 looks a lot scarier than it actually is.
-}

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE InstanceSigs #-}
module Day05 where
import Control.Arrow ((>>>))
import Data.Bifunctor (first)
import Control.Applicative (Alternative (empty, (<|>)))
import Data.Char (isDigit, intToDigit, digitToInt)
import Data.Foldable (asum)
import Control.Monad (void, replicateM)
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import Text.Printf (printf)
import Data.List

{-
 Today's puzzle is about a microwave with a very strange keypad. Its screen
 starts at 0, and each button changes the number on it. Our input is the list
 of buttons, like this sample:
-}

sample :: String
sample = "[9] [*9] [/2] [1->9] [oct] [bksp]"

{-
 Here's what each button does:
 - **[n]**    - appends the digit `n` to the end of the number
 - **[\*n]**   - multiplies the number by `n`
 - **[/n]**   - divides the number by `n` (rounded down)
 - **[a->b]** - replaces every digit `a` with `b`
 - **[oct]**  - rewrites the number in octal (so 8 becomes 10)
 - **[bksp]** - deletes the last digit

 For part 1, we need every number the screen can show after exactly 3 button
 presses (pressing the same button more than once is fine). The answer is the
 sum of those numbers.

 We model the buttons with one constructor each:
-}

data Button = Append Int
            | Mul Int
            | Repl Int Int
            | Div Int
            | Oct
            | Bksp
            deriving (Show, Eq, Ord)

{-
 There are only a handful of buttons and we only press 3, so brute force will
 do: we try every combination of 3 buttons.

 Before that, though, we need to parse the buttons. So I figured "hey, let's
 write a parser, it's been a while"
-}

{-
 ## Our own parser!

 I like to follow the old rhyme:
 > A parser for things is a function from strings to lists of pairs of things and strings.

 Except here we're using a very special kind of list, the `Maybe` "list"!

 No really, if you think about it, `Maybe` is a list that holds 0 or 1 items.
 A real list could hold every way to parse the input, while `Maybe` holds at
 most one: the first that works. That keeps things simple, but it will come
 back to bite us later.
-}

newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

{-
 This is enough to write our first parser combinators!

 - `charIf` - parses a char that satisfies a condition
 - `char`   - parses a literal char
-}

charIf :: (Char -> Bool) -> Parser Char
charIf cond = Parser $ \case
  (x:xs) | cond x -> Just (x, xs)
  _               -> Nothing

-- >>> runParser (charIf (== '*')) "*"
-- Just ('*',"")
-- >>> runParser (charIf (== '*')) "1"
-- Nothing

char :: Char -> Parser Char
char c = charIf (== c)

-- >>> runParser (char 'a') "a"
-- Just ('a',"")
-- >>> runParser (char 'a') "b"
-- Nothing

{-
 Now, this is cool, but it only gets us characters. Let's pump things up by
 making our `Parser` a `Functor`, so we can `fmap` over the result of a parser.
-}

instance Functor Parser where
  fmap :: (a -> b) -> Parser a -> Parser b
  fmap f (Parser parse) = Parser $ (first f <$>) . parse

{-
 And with this, we can parse a digit very concisely! (It's called `int`
 because it gives us an `Int`, but it only reads one digit, which is all our
 buttons need.)
-}

int :: Parser Int
int = digitToInt <$> charIf isDigit

{-
 Next, we'd like to parse a whole string, like `oct`.

 For that, we make `Parser` an `Applicative`, which lets us run parsers one
 after the other and combine their results.
-}

instance Applicative Parser where
  (<*>) :: Parser (a -> b) -> Parser a -> Parser b
  (<*>) (Parser f) (Parser parse)
    = Parser $ \str -> do
      (g, rest) <- f str
      (res, rest') <- parse rest
      pure (g res, rest')
  pure a = Parser $ \str -> Just (a, str)

{-
 Now we can write the `string` combinator in one line. `traverse` runs `char`
 on each character of the string, one after the other, and collects the
 results back into a string, all inside the `Parser` applicative. If any
 character doesn't match, the whole thing fails.

 How good does that look?
-}

string :: String -> Parser String
string = traverse char

{-
 Without `Applicative`, we'd have to mess around with the parser's internals:
-}

string' :: String -> Parser String
string' [] = Parser $ \rest -> Just ("", rest)
string' (x:xs) = Parser $ \case
  (y:ys) | x == y -> runParser (string' xs) ys
  _               -> Nothing

{-
 Let's continue. `optional` is straightforward, you can tell what it does
 just from its type: it never fails, and gives `Nothing` when the parser it
 wraps does.
-}

optional :: Parser a -> Parser (Maybe a)
optional parse = Parser $ \str -> case runParser parse str of
  Nothing        -> Just (Nothing, str)
  Just (a, rest) -> Just (Just a, rest)

{-
 The last thing missing is the `Alternative` instance. It lets us use `<|>`
 (try one parser, and if it fails, try the other) and `asum` (try a whole list
 of parsers in order). Two very useful functions.
-}

instance Alternative Parser where
  empty = Parser $ const Nothing
  (<|>) (Parser lParser) (Parser rParser) = Parser $ \str -> lParser str <|> rParser str

-- >>> runParser (char 'a' <|> char 'b') "a"
-- Just ('a',"")
-- >>> runParser (asum [char 'a', char 'b']) "b"
-- Just ('b',"")

{-
 With `<|>`, `many` reads just like its definition: parse one thing followed
 by `many` more, or, if that fails, parse nothing at all.
-}

many :: Parser a -> Parser [a]
many p = ((:) <$> p <*> many p) <|> pure []

-- >>> runParser (many int) "12345"
-- Just ([1,2,3,4,5],"")
-- >>> runParser (many int) ""
-- Just ([],"")

{-
 `sepBy` parses a list of things separated by something: one thing, then
 `many` separator-and-thing pairs. A trailing separator is left alone for
 whatever parser comes next.
-}

sepBy :: Parser () -> Parser a -> Parser [a]
sepBy sep p = ((:) <$> p <*> many (sep *> p)) <|> pure []

-- >>> runParser (sepBy (void $ char ',') int) "1,2,3"
-- Just ([1,2,3],"")
-- >>> runParser (sepBy (void $ char ',') int) "1"
-- Just ([1],"")
-- >>> runParser (sepBy (void $ char ',') int) "1,"
-- Just ([1],",")

{-
 Finally, we have all the combinators we need, so let's parse a button!
 It uses each of those classes.

 **Notice:** `parseRepl` comes before `parseAppend` in the list. A replace
 button like `[1->9]` starts with a digit, and a digit on its own is a valid
 append. If `parseAppend` came first, it would parse the `1`, then `char ']'`
 would fail on `->9]`. And because our `Maybe` parser only keeps its first
 success, it never goes back to try `parseRepl`. That's the `Maybe` list
 biting us: a parser built on real lists would have kept both options.

 One way to fix it would be to `map (<* char ']')` over the list, so that
 each alternative has to parse all the way to the closing bracket.
-}

parseButton :: Parser Button
parseButton = char '[' *> parseSomeButton <* char ']'
  where
  parseSomeButton = asum [ parseRepl, parseAppend , parseMul, parseDiv, parseOct, parseBksp ]
  parseAppend = Append <$> int
  parseMul    = char '*' *> (Mul <$> int)
  parseDiv    = char '/' *> (Div <$> int)
  parseRepl   = Repl <$> (int <* string "->") <*> int
  parseOct    = Oct <$ string "oct"
  parseBksp   = Bksp <$ string "bksp"

-- sanity test
testParser :: Bool
testParser =
  runParser parseButton "[1]" == Just (Append 1, "")
    && runParser parseButton "[*1]" == Just (Mul 1, "")
    && runParser parseButton "[/1]" == Just (Div 1, "")
    && runParser parseButton "[1->2]" == Just (Repl 1 2, "")
    && runParser parseButton "[oct]" == Just (Oct, "")
    && runParser parseButton "[bksp]" == Just (Bksp, "")

-- >>> testParser 
-- True

{-
 At last! We can parse the input: buttons separated by spaces.

 We use `fromJust` because we know the input is well formed, and `fst` to keep
 the buttons and drop whatever input is left over.
-}

parseButtons :: String -> [Button]
parseButtons = fst . fromJust . runParser (sepBy ws parseButton)
  where
  ws = void $ char ' '

{-
 Alright, time to get back to the problem: press every combination of 3
 buttons, and collect the different numbers they leave on the screen.
-}

{-
 We start with `click`: given a button and a number, it returns the new
 number. Pretty simple. Most buttons are plain arithmetic, while `Repl` and
 `Oct` work on the number's digits as a string.
-}

-- Interpreter
click :: Button -> Int -> Int
click (Append n) = (* 10) >>> (+ n)
click (Mul n) = (* n)
click (Div n) = (`div` n)
click (Repl a b) = read . map (\c -> if intToDigit a == c then intToDigit b else c) . show
click Oct = read . printf "%o"
click Bksp = (`div` 10)

{-
 `allNumbers` tries every combination of three buttons. `replicateM 3 buttons`
 gives us every list of 3 presses, and `foldl (flip click) 0` presses them in
 order, starting from 0.
-}

allNumbers :: [Button] -> [Int]
allNumbers buttons = uniq [foldl (flip click) 0 presses | presses <- replicateM 3 buttons]

{-
 `uniq` is very simple: we put all the numbers in a set and take them back out.

 > **Why not `nub`?** Well, `nub` only requires `Eq a`, so all it can do is
 > compare every number with every other one, which takes `O(n²)`. With `Ord`,
 > a `Set` does the same work in `O(n log n)`. (`containers` also ships this
 > as `nubOrd`, in `Data.Containers.ListUtils`.)
-}

uniq :: (Ord a) => [a] -> [a]
uniq = Set.toList . Set.fromList 

{-
 Et voilà: parse the buttons, find all the numbers, and sum them.
-}

part1 :: String -> Int
part1 = parseButtons >>> allNumbers >>> sum

{-
 ## Part 2 looks scary
 Or at least it looks a lot scarier than it actually is.

 Now we can press as many buttons as we like, and we need every number the
 screen can show, as long as it never goes over 4 digits. The answer is again
 the sum.

 Any number of presses sounds like it could go on forever, but there are only
 10,000 numbers with 4 digits or fewer. So we can think of it as a graph:
 every number is a node, and every button is an edge from one number to
 another. We need every number we can reach from 0.

 Here's how we'll go about it:
 - We carry a `Set Int` of the numbers we've found
 - From each number `A`, we press every button, which takes us to a number `B`
   - if `B` is over 9999, we've hit the edge, so `A` goes in the set
   - if `B` is already in the set, `A` goes in the set too
   - otherwise, we carry on from `B`, recursively

 The order of the buttons matters here. We sort them first, and since `Ord`
 is derived, the `Append` buttons come first, in the order of the
 constructors. Appending a digit makes the number bigger, so from any number
 we quickly hit the edge and start filling the set. Later presses then land on
 numbers already in the set, which keeps us from walking in circles.

 It isn't bulletproof: with other buttons it could miss numbers or loop
 forever (a lone `[1]` button only finds `1111`). A breadth-first search with
 a set of visited numbers would be the safe choice, but for our input this
 finds every number.
-}

-- requires btns to be sorted
findAllNumbers :: Set.Set Int -> Int -> [Button] -> Set.Set Int
findAllNumbers set n btns = foldl transition set nextNumbers
  where
  nextNumbers = map (`click` n) btns
  transition :: Set.Set Int -> Int -> Set.Set Int
  transition found next
    | next > 9999 || Set.member next found = Set.insert n found
    | otherwise                            = findAllNumbers found next btns

{-
 Et voilà: parse the buttons, sort them, search from 0, and sum.
-}

part2 :: String -> Int
part2 = parseButtons >>> sort >>> findAllNumbers Set.empty 0 >>> sum
