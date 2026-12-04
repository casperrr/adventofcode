-- Advent of code - Day 1 --
module Day1 where

import Util.FetchInput ( fetchBodyStr, inputAOCURL )

day1Input :: IO [String]
day1Input = lines <$> fetchBodyStr (inputAOCURL 1)