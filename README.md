# Advent of Code 2026 - Haskell Solutions

My [Advent of Code 2026](https://adventofcode.com/2026) solutions. Each day is also a post on [bhugo.dev](https://bhugo.dev/blog/advent-of-code-2026/), with the explanation and the code side by side.

## Writing a day

Solutions are plain Haskell. The explanation lives in comment blocks:

- A comment that opens with `{-` alone on a line and closes with `-}` alone on a line is **markdown prose**.
- Everything else is code, including pragmas, one-line `{- ... -}` comments and `--` comments.
- The first prose block starts with the post's frontmatter between `---` lines. A day without frontmatter stays off the blog.

```haskell
{-
---
title: "Day 1: Some Title"
description: "One line for the post card."
pubDate: 2026-12-01
tags: [Haskell, Advent of Code]
draft: true
---

Intro prose.
-}
module Day01 where

{-
## Part 1

Explanation, shown next to the code below it.
-}
part1 :: String -> Int
part1 = ...
```

New day checklist:

1. Create `src/DayNN.hs`.
2. Add it to `src/AllDays.hs`.
3. Put your input in `assets/dayNN-input.txt` and, once solved, a `day,part1,part2` line in `assets/expected-responses.txt`.

## Running

Puzzle inputs aren't included, since Advent of Code [doesn't allow redistributing them](https://adventofcode.com/2026/about#faq_copying).

```bash
stack run aoc -- --day 1 --part 1   # one part
stack run aoc                       # everything
stack test                          # check answers against expected-responses.txt
```

## Publishing

From the blog repo:

```bash
npm run sync:aoc            # convert every DayNN.hs into a post
npm run sync:aoc -- --watch # keep converting while you write
```
