module Day12 where

import "this" Prelude

import AOC

import Data.HashSet   qualified as S
import Data.Vector    qualified as V
import Text.Parsec


type Input   = (Shapes, Regions)
type Shapes  = V.Vector Shape
type Regions = V.Vector Region
type Shape   = HashSet Point

data Region = Region
  { rWidth  :: Int
  , rHeight :: Int
  , rAmount :: V.Vector Int
  }
  deriving Show


parseInput :: String -> Input
parseInput = parseWith do
  shapes  <- many shape
  regions <- many region
  pure (V.fromList shapes, V.fromList regions)
  where
    shape = try do
      number
      symbol ":"
      points <- traverse row [0..2]
      spaces
      pure $ S.fromList $ catMaybes $ concat points
    row y = do
      traverse (col y) [0..2] <* newline
    col y x = do
      choice
        [ Just (Point x y) <$ char '#'
        , Nothing          <$ char '.'
        ]
    region = do
      w <- number
      symbol "x"
      h <- number
      symbol ":"
      s <- many1 digit `sepBy` char ' '
      spaces
      pure $ Region w h $ V.fromList $ map read s


part1 :: Input -> Int
part1 (shapes, regions) = sum $ regions <&> \Region {..} ->
  let
    available = rWidth * rHeight
    convenient = 9 * sum rAmount
  in
    fromEnum $ available >= convenient

part2 :: Input -> Int
part2 = undefined


run :: String -> IO ()
run rawData = do
  let realInput = parseInput rawData
  putStrLn "# Part 1"
  traverse_ print $ snd realInput
  print $ part1 realInput
  -- putStrLn "# Part 2"
  -- print $ part2 testInput
  -- print $ part2 realInput
