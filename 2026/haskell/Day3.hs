-- Advent of code 2026 - Day 3 --
module Day3 where

import Util.FetchInput ( fetchBodyStr, inputAOCURL )

day3Input :: IO [String]
day3Input = lines <$> fetchBodyStr (inputAOCURL 3)

e1 :: [String]
e1 = lines "#.###\n.##.#\n##.##\n.#.#.\n.##.#"
e2 :: [String]
e2 = lines ".#..#\n.....\n.....\n.#..#\n....."
e3 :: [String]
e3 = lines "..#..\n.....\n#...#\n.....\n..#.."
e4 :: [String]
e4 = lines "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#"
e5 :: [String]
e5 = lines "#.###\n.##.#\n##.##\n.#.#.\n.##.#"
e6 :: [String]
e6 = lines "#####\n#####\n#####\n#####\n#####"
e7 :: [String]
e7 = lines "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#.."

-- consume '.' until '#' , then consume until next '#' 
-- search for '#' in expected positions.

getSquare :: [String] -> Int -> Int -> Int -> Maybe String
getSquare grid r c s
    | r + s >= length grid        = Nothing
    | c + s >= length (head grid) = Nothing
    | otherwise = Just [grid !! r     !! c,
                        grid !! (r+s) !! c,
                        grid !! r     !! (c+s),
                        grid !! (r+s) !! (c+s)]

isSquare :: [String] -> Int -> Int -> Int -> Bool
isSquare grid r c s = case getSquare grid r c s of
    Nothing -> False
    Just sq -> all (== '#') sq

candidates :: [String] -> [(Int, Int, Int)]
candidates grid =
    [ (r, c, s) |
        r <- [0..length grid - 1],
        c <- [0..length (head grid) - 1],
        s <- [1..min (length grid - r) (length (head grid) - c)]
    ]

d3p1 :: [String] -> Int
d3p1 grid = length $ filter (\(r,c,s) -> isSquare grid r c s) (candidates grid)

-- Part 2 - Any rotation of square is valid

type Point = (Int, Int)

rot90 :: Point -> Point
rot90 (r, c) = (c, -r)

subVec :: Point -> Point -> Point
subVec (r1, c1) (r2, c2) = (r2 - r1, c2 - c1)

addVec :: Point -> Point -> Point
addVec (r1, c1) (r2, c2) = (r1 + r2, c1 + c2)

findSquare :: Point -> Point -> [Point]
findSquare p1 p2 = [p1 `addVec` v, p2 `addVec` v]
    where v = rot90 $ subVec p1 p2

listCoords :: [String] -> [(Point, Char)]
listCoords grid = [((r, c), grid !! r !! c) |
                     r <- [0..length grid - 1],
                     c <- [0..length (head grid) - 1]]

listCoordsFiltered :: [String] -> [Point]
listCoordsFiltered grid = [p | (p, ch) <- listCoords grid, ch == '#']

isSquare2 :: [String] -> (Point, Point) -> Bool
isSquare2 grid (p1, p2) = all (\p -> inBounds p && grid !! fst p !! snd p == '#') (findSquare p1 p2)
    where inBounds (r, c) = r >= 0 && r < length grid && c >= 0 && c < length (head grid)

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x:xs) = [(x, y) | y <- xs] ++ pairs xs

d3p2 :: [String] -> Int
d3p2 grid = half $ length $ filter (isSquare2 grid) (pairs $ listCoordsFiltered grid)
    where half n = n `div` 2

----------------------------------------------------------------------

day3 :: IO Int
day3 = d3p1 <$> day3Input

day3' :: IO Int
day3' = d3p2 <$> day3Input