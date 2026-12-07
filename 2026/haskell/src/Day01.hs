module Day01 where

import "this" Prelude

type Input = [Int]

parseInput :: String -> Input
parseInput = map read . lines


part1 :: Input -> Int
part1 = product . map groupValue . take 3 . sortOn (\g -> -length g) . group . sort

part2 :: Input -> Int
part2 = product . map groupValue . take 3 . sortOn length . group . sort

groupValue :: [Int] -> Int
groupValue = \case
  (x:_) -> x
  _ -> error "empty group"


example :: String
example = "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76\n"

run :: String -> IO ()
run rawData = do
  let testInput = parseInput example
      realInput = parseInput rawData
  putStrLn "# Part 1"
  print $ part1 testInput
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 testInput
  print $ part2 realInput
