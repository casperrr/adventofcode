-- Advent of code - Day 1 --
module Day1 where

import Util.FetchInput ( fetchBodyStr, inputAOCURL )
import Data.List
import Data.Ord

e1 :: [Int]
e1 = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]

day1Input :: IO [Int]
day1Input = map read . lines <$> fetchBodyStr (inputAOCURL 1)

findIdsCommon :: [Int] -> [Int]
findIdsCommon = map head . take 3 . sortOn (Down . length) . group . sort

-- Part 2 - thingamabobs, thingamajigs and screws

findIdsUncommon :: [Int] -> [Int]
findIdsUncommon = map head . take 3 . sortOn length . group . sort

--------------------------------------------------------------------------------------

day1 :: IO Int
day1 = product . findIdsCommon <$> day1Input

day1' :: IO Int
day1' = product . findIdsUncommon <$> day1Input