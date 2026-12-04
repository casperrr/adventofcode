module Main where
import Day1 (day1, day1')
-- import Day2 (day2, day2')
-- import Day3 (day3, day3')
-- import Day4 (day4, day4')
-- import Day5 (day5, day5')
-- import Day6 (day6, day6')
-- import Day7

main :: IO ()
main = do
    putStrLn "===== Day 1 ====="
    d1p1 <- day1
    putStrLn $ "Part 1: " ++ show d1p1
    d1p2 <- day1'
    putStrLn $ "Part 2: " ++ show d1p2