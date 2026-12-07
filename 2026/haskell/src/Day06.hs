module Day06 where

import "this" Prelude

import AOC

import Data.HashMap.Strict qualified as Map
import Data.HashSet        qualified as Set
import Data.List.Extra     (nubOrd)
import Safe
import Text.Parsec


type Input      = HashMap Node [Node]
type Node       = Int
type Coordinate = Int

parseInput :: String -> Input
parseInput = Map.fromListWith (++) . concat . parseLinesWith line
  where
    line = do
      x <- number
      symbol "-"
      ys <- number `sepBy` symbol ","
      pure do
        y <- ys
        [(x,[y]), (y,[x])]

{-

  1  2  3  4  5

  6  7  8  9 10

 11 12 13 14 15

 16 17 18 19 20

 21 22 23 24 25

-}


findCorners :: Input -> [Node]
findCorners input = do
  (value, neighbs) <- Map.toList input
  guard $ length neighbs == 2
  pure value

anyCorner :: Input -> Node
anyCorner = fromMaybe (error "corner not found") . headMay . findCorners

neighbours :: Input -> Node -> [Node]
neighbours = fromMaybe (error "nodes not found") ... flip Map.lookup

adjacentCorner :: Input -> Node -> Node
adjacentCorner input corner = go (Set.singleton corner) corner
  where
    go seen node =
      let nextNode = fromMaybe (error "corner not found") $ headMay do
            neighbour <- neighbours input node
            guard $ not $ neighbour `Set.member` seen
            let neighbour2 = neighbours input neighbour
            case length neighbour2 of
              2 -> pure $ Right neighbour
              3 -> pure $ Left  neighbour
              _ -> []
      in case nextNode of
           Right c -> c
           Left  e -> go (Set.insert e seen) e

assignCoordinates :: Input -> Node -> HashMap Node Coordinate
assignCoordinates input corner = go 0 (Set.singleton corner) [corner]
  where
    go _ _ [] =
      Map.empty
    go !steps !seen nodes =
      let nextNodes = nubOrd do
            node <- nodes
            neighbour <- neighbours input node
            guard $ not $ neighbour `Set.member` seen
            pure neighbour
      in
        Map.fromList (map (,steps) nodes) <>
        go (steps+1) (seen <> Set.fromList nextNodes) nextNodes


part1 :: Input -> Node
part1 input = go (Set.fromList corners) corners
  where
    corners = findCorners input
    go _    []       = error "center not found"
    go _    [center] = center
    go seen nodes    =
      let nextNodes = nubOrd do
            node <- nodes
            neighbour <- neighbours input node
            guard $ not $ neighbour `Set.member` seen
            pure neighbour
      in go (seen <> Set.fromList nextNodes) nextNodes

part2 :: Input -> Int -> (Int, Int) -> (Int, Int) -> (Int, Int)
part2 input t (rx1, ry1) (rx2, ry2)
  | (rdx `mod` fdx) == 0 && (rdy `mod` fdy) == 0 =
    (rx1 + (tx - fx1) * div (rx2 - rx1) (fx2 - fx1), ry1 + (ty - fy1) * div (ry2 - ry1) (fy2 - fy1))
  | (rdx `mod` fdy) == 0 && (rdy `mod` fdx) == 0 =
    (rx1 + (ty - fy1) * div (rx2 - rx1) (fy2 - fy1), ry1 + (tx - fx1) * div (ry2 - ry1) (fx2 - fx1))
  | otherwise =
    error "nonsensical coordinates"
  where
    corner1 = anyCorner input
    corner2 = adjacentCorner input corner1
    xs = (,0) <$> assignCoordinates input corner1
    ys = (0,) <$> assignCoordinates input corner2
    arbitrary = Map.unionWith (\(x, _) (_, y) -> (div (x + y) 2, div (x - y) 2)) xs ys
    coordinates = fromMaybe (error "node not found") . flip Map.lookup arbitrary
    (fx1, fy1) = coordinates 1
    (fx2, fy2) = coordinates 2
    (tx, ty)   = coordinates t
    rdx = abs (rx2 - rx1)
    rdy = abs (ry2 - ry1)
    fdx = abs (fx2 - fx1)
    fdy = abs (fy2 - fy1)


example :: String
example = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"

run :: String -> IO ()
run rawData = do
  let testInput = parseInput example
      realInput = parseInput rawData
  putStrLn "# Part 1"
  print $ part1 testInput
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 testInput 7 (11, 20) (10, 22)
  print $ part2 realInput 2026 (47, 30) (29, 59)
