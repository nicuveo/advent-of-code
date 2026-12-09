module Day07 where

import "this" Prelude

import AOC

import Data.HashMap.Strict qualified as HashMap
import Data.List           qualified as List
import Data.List.NonEmpty  qualified as NE
import Data.Map            qualified as Map
import Text.Parsec         hiding (State, between)


type Location = String

data Position
  = Absolute Point
  | Relative Location Point
  | Between  Location Location
  deriving (Show, Eq, Ord, Generic)

instance Hashable Position where

type Input = HashMap Location (NonEmpty Position)

parseInput :: String -> Input
parseInput = HashMap.fromListWith (<>) . parseLinesWith instruction
  where
    instruction = do
      current  <- location
      position <- tryAll [absolute, relative, between]
      pure (current, position)
    location = do
      many1 letter <* spaces
    absolute = do
      symbol "is at"
      x <- number
      symbol ","
      y <- number
      pure $ NE.singleton $ Absolute $ Point x y
    relative = do
      symbol "is"
      dx <- number
      symbol ","
      dy <- number
      symbol "from"
      other <- location
      pure $ NE.singleton $ Relative other (Point dx dy)
    between = do
      symbol "is between"
      name1 <- location
      symbol "and"
      name2 <- location
      pure $ NE.singleton $ Between name1 name2

part1 :: Input -> (Int, Int)
part1 instructions = (rx, ry)
  where
    Point rx ry = retrieve "SHOVEL"
    positions = Map.fromList do
      (location, position :| _) <- HashMap.toList instructions
      pure $ (location,) $ case position of
        Absolute p     -> p
        Relative l v   -> retrieve l + v
        Between  l1 l2 ->
          let Point x1 y1 = retrieve l1
              Point x2 y2 = retrieve l2
          in  Point ((x1 + x2) `div` 2) ((y1 + y2) `div` 2)
    retrieve l = case Map.lookup l positions of
      Just p  -> p
      Nothing -> error $ "key " ++ l ++ " not found"

part2 :: Input -> (Int, Int)
part2 = flip evalState HashMap.empty . go . expandInstructions
  where
    go :: [(Location, Position)] -> State (HashMap Location Point) (Int, Int)
    go insts = do
      sequence_ do
        ((l1, Between a1 a2):rest) <- List.tails insts
        (l2, Between b1 b2)        <- rest
        pure $
          if | l1 == l2 && a1 == b1 -> processEquality a2 b2
             | l1 == l2 && a1 == b2 -> processEquality a2 b1
             | l1 == l2 && a2 == b1 -> processEquality a1 b2
             | l1 == l2 && a2 == b2 -> processEquality a1 b1
             | a1 == b2 && a2 == b1 -> processEquality l1 l2
             | a1 == b1 && a2 == b2 -> processEquality l1 l2
             | otherwise            -> pure ()
      maybeInstructions <- traverse processInstruction insts
      let newInstructions = catMaybes maybeInstructions
      retrieve "X" >>= \case
        Just (Point rx ry) -> pure (rx, ry)
        Nothing            -> go newInstructions

    processEquality l1 l2 = do
      position1 <- retrieve l1
      position2 <- retrieve l2
      case (position1, position2) of
        (Just  p, Nothing) -> update l2 p
        (Nothing, Just  p) -> update l1 p
        _                  -> pure ()

    processInstruction entry@(location, inst) = case inst of
      Absolute position -> do
        update location position
        pure Nothing
      Relative other delta -> do
        position1 <- retrieve location
        position2 <- retrieve other
        case (position1, position2) of
          (Just _, Just _) ->
            pure Nothing
          (Just p, Nothing) -> do
            update other $ p - delta
            pure Nothing
          (Nothing, Just p) -> do
            update location $ p + delta
            pure Nothing
          (Nothing, Nothing) -> do
            pure $ Just entry
      Between other1 other2 -> do
        position1 <- retrieve location
        position2 <- retrieve other1
        position3 <- retrieve other2
        case (position1, position2, position3) of
          (Just _, Just _, Just _) ->
            pure Nothing
          (Just p, Just o, Nothing) -> do
            update other2 $ o + 2 .* (p - o)
            pure Nothing
          (Just p, Nothing, Just o) -> do
            update other1 $ o + 2 .* (p - o)
            pure Nothing
          (Nothing, Just (Point ox1 oy1), Just (Point ox2 oy2)) -> do
            update location $ Point ((ox1 + ox2) `div` 2) ((oy1 + oy2) `div` 2)
            pure Nothing
          _ -> do
            pure $ Just entry

    retrieve l = do
      gets (HashMap.lookup l)

    update l p = do
      modify (HashMap.insert l p)

expandInstructions :: Input -> [(Location, Position)]
expandInstructions = findEquivalences . duplicateRelative . flatten
  where
    flatten m = do
      (k, is) <- HashMap.toList m
      (k,) <$> NE.toList is

    duplicateRelative instructions = instructions ++ do
      (l, Relative o d) <- instructions
      pure (o, Relative l (-d))

    findEquivalences instructions = instructions ++ do
      let relativeMap = HashMap.fromListWith (++) do
            (l, Relative o d) <- instructions
            pure (l, [(o, d)])
          betweenMap = HashMap.fromListWith (++) do
            (l, Between a b) <- instructions
            pure ((min a b, max a b), [l])
      (l, Between a b) <- instructions
      (a2, ad) <- fold $ HashMap.lookup a relativeMap
      (b2, bd) <- fold $ HashMap.lookup b relativeMap
      guard $ ad == bd
      other <- fold $ HashMap.lookup (min a2 b2, max a2 b2) betweenMap
      guard $ other /= l
      [(l, Relative other ad), (other, Relative l (-ad))]

example :: String
example = "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"

run :: String -> IO ()
run rawData = do
  let testInput = parseInput example
      realInput = parseInput rawData
  putStrLn "# Part 1"
  print $ part1 testInput
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 realInput
