module Day03 where

import "this" Prelude

import AOC

import Data.HashSet   qualified as Set
import Data.List      qualified as List


type Input = [Point]

parseInput :: String -> Input
parseInput i = do
  (y, l) <- zip [0..] $ lines i
  (x, c) <- zip [0..] l
  guard $ c == '#'
  pure $ Point x y


part1 :: Input -> Int
part1 trees = sum do
  (firstTree:otherTrees) <- List.tails trees
  secondTree <- otherTrees
  guard $ px secondTree == px firstTree
  let
    dx = px secondTree - px firstTree
    dy = py secondTree - py firstTree
    thirdTree  = firstTree + Point (-dy) dx
    fourthTree = thirdTree + Point dx dy
  pure $ fromEnum $ Set.member thirdTree treeSet && Set.member fourthTree treeSet
  where
    treeSet = Set.fromList trees

part2 :: Input -> Int
part2 trees = sum do
  (firstTree:otherTrees) <- List.tails trees
  secondTree <- otherTrees
  guard $ px secondTree > px firstTree
  let
    dx = px secondTree - px firstTree
    dy = py secondTree - py firstTree
    thirdTree  = firstTree + Point (-dy) dx
    fourthTree = thirdTree + Point dx dy
  pure $ fromEnum $ Set.member thirdTree treeSet && Set.member fourthTree treeSet
  where
    treeSet = Set.fromList trees


run :: String -> IO ()
run rawData = do
  let realInput = parseInput rawData
  putStrLn "# Part 1"
  print $ part1 realInput
  putStrLn "# Part 2"
  print $ part2 realInput
