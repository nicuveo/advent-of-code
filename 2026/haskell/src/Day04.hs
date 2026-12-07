module Day04 where

import "this" Prelude

import Data.List.Split (chunksOf)


data Color
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Show, Eq, Ord, Enum, Bounded)

type Input   = [Barcode]
type Barcode = [Maybe Color]

parseInput :: String -> Input
parseInput = map (map parseColor) . lines
  where
    parseColor = \case
      'r' -> Just Red
      'o' -> Just Orange
      'y' -> Just Yellow
      'g' -> Just Green
      'b' -> Just Blue
      'v' -> Just Violet
      '?' -> Nothing
      c   -> error $ "incorrect color: " ++ [c]


part1 :: Input -> Int
part1 = sum . map findSmallestChunkSize

part2 :: Input -> Int
part2 = findSmallestChunkSize . concat

findSmallestChunkSize :: Barcode -> Int
findSmallestChunkSize barcode = testChunkSize 1
  where
    testChunkSize !chunkSize =
      if valid chunkSize (chunksOf chunkSize barcode)
      then chunkSize
      else testChunkSize (chunkSize+1)
    valid size =
      go $ Nothing <$ [1..size]
    go p = \case
      []     -> True
      (c:cs) -> case match p c of
        Just p' -> go p' cs
        Nothing -> False
    match p c = sequence do
      (lhs, rhs) <- zip p c
      pure $ case (lhs, rhs) of
               (Nothing, _)       -> Just rhs
               (Just _,  Nothing) -> Just lhs
               (Just l,  Just r ) -> if l == r then Just lhs else Nothing


example1 :: String
example1 = "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"

example2 :: String
example2 = "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r"

run :: String -> IO ()
run rawData = do
  let testInput1 = parseInput example1
      testInput2 = parseInput example2
      realInput  = parseInput rawData
  putStrLn "# Part 1"
  print $ part1 testInput1
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 testInput2
  print $ part2 realInput
