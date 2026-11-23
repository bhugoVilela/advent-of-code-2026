{-
---
title: "Day 1: Placeholder"
description: "A stand-in until the first puzzle unlocks on December 1st."
pubDate: 2026-12-01
tags: [Haskell, Advent of Code]
draft: true
---

This file shows the format. A comment block that opens with `{-` alone on a line
and closes with `-}` alone on a line is **markdown prose**. Everything else is code.

Each prose block sits next to the code that follows it.
-}
module Day01 where

{-
## Part 1

Count the lines of the input. Comments that don't follow the rule above,
like the one-liner below, stay in the code column.
-}
part1 :: String -> Int
part1 = length . lines -- a regular code comment

{-
## Part 2

Count the words instead.
-}
part2 :: String -> Int
part2 = length . words
