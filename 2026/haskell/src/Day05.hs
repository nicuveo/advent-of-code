module Day05 where

import "this" Prelude

import AOC

import Data.Char       (digitToInt)
import Data.HashSet    qualified as Set
import Data.List.Extra (nubOrd)
import Text.Parsec


data Button
  = Append   Int
  | Multiply Int
  | Divide   Int
  | Replace  Int Int
  | Octal
  | Backspace
  deriving (Show, Eq)

type Input = [Button]

parseInput :: String -> Input
parseInput = parseWith $ button `sepBy` spaces
  where
    button = brackets $ tryAll
      [parseReplace, parseAppend, parseMultiply, parseDivide, parseOctal, parseBackspace]
    parseReplace = do
      lhs <- digit
      string "->"
      rhs <- digit
      pure $ Replace (digitToInt lhs) (digitToInt rhs)
    parseAppend = do
      x <- digit
      pure $ Append (digitToInt x)
    parseMultiply = do
      string "*"
      x <- number
      pure $ Multiply x
    parseDivide = do
      string "/"
      x <- number
      pure $ Divide x
    parseOctal = do
      string "oct"
      pure Octal
    parseBackspace = do
      string "bksp"
      pure Backspace


press :: Button -> Int -> Int
press button value = case button of
  Append x ->
    value * 10 + x
  Multiply x ->
    value * x
  Divide x ->
    value `div` x
  Replace from to ->
    replace from to value
  Octal ->
    octal value
  Backspace ->
    value `div` 10

replace :: Int -> Int -> Int -> Int
replace from to value =
  let (x, y) = value `divMod` 10
      r = if x > 0 then replace from to x else 0
  in  if y == from
      then r * 10 + to
      else r * 10 + y

octal :: Int -> Int
octal value =
  let (x, y) = value `divMod` 8
      r = if x > 0 then octal x else 0
  in  r * 10 + y


step :: [Button] -> [Int] -> [Int]
step buttons values = nubOrd $ press <$> buttons <*> values

part1 :: Input -> Int
part1 buttons = sum $ nubOrd $ step0 ++ step1 ++ step2 ++ step3
  where
    step0 = [0]
    step1 = step buttons step0
    step2 = step buttons step1
    step3 = step buttons step2

part2 :: Input -> Int
part2 buttons = go (Set.singleton 0) [0]
  where
    go seen [] = sum seen
    go seen values =
      let newStates = nubOrd do
            candidate <- step buttons values
            guard $ not $ candidate `Set.member` seen
            guard $ candidate <= 9999
            pure candidate
      in go (seen <> Set.fromList newStates) newStates


example :: String
example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

run :: String -> IO ()
run rawData = do
  let testInput = parseInput example
      realInput = parseInput rawData
  print $ sort $ step testInput $ step testInput $ step testInput [0]
  putStrLn "# Part 1"
  print $ part1 testInput
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 testInput
  print $ part2 realInput
