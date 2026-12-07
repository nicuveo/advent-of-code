module Day02 where

import "this" Prelude

data Waypoint
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Show, Eq, Ord, Enum, Bounded)

type Input = [Waypoint]

parseInput :: String -> Input
parseInput = mapMaybe \case
  'r'  -> Just Red
  'o'  -> Just Orange
  'y'  -> Just Yellow
  'g'  -> Just Green
  'b'  -> Just Blue
  'v'  -> Just Violet
  '\n' -> Nothing
  c    -> error $ "incorrect waypoint: " ++ [c]


part1 :: Input -> Int
part1 = snd . foldl' go (Red, 0)
  where
    go :: (Waypoint, Int) -> Waypoint -> (Waypoint, Int)
    go (current, steps) target
      | current == target = (target, steps + 6)
      | otherwise         = (target, steps + (fromEnum target - fromEnum current) `mod` 6)

part2 :: Input -> Int
part2 = part1 . reorder
  where
    reorder = sortOn \case
      Red      -> -6
      waypoint -> -fromEnum waypoint


run :: String -> IO ()
run rawData = do
  let realInput = parseInput rawData
  putStrLn "# Part 1"
  print $ part1 $ parseInput "roygbv"
  print $ part1 $ parseInput "vbgyor"
  print $ part1 $ parseInput "vvvvvv"
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 $ parseInput "vrvbvg"
  print $ part2 $ parseInput "groovyyoyo"
  print $ part2 $ parseInput "roygbvroygbvroygbv"
  print $ part2 realInput
