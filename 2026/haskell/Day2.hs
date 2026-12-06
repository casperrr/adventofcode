-- Advent of code 2026 - Day 2 --
module Day2 where

import Util.FetchInput ( fetchBodyStr, inputAOCURL )
import Data.List
import Data.Char (ord)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import Data.Functor ( (<&>) )

e1 :: String
e1 = "obbvb"

day2Input :: IO String
day2Input = init <$> fetchBodyStr (inputAOCURL 2)

wps :: String
wps = "roygbv"

wpsi :: String
wpsi = wps ++ wpsi

idxs :: [(Char, Int)]
idxs = zip wps [0..]

wpsIdx :: Char -> Int
wpsIdx 'r' = 0
wpsIdx 'o' = 1
wpsIdx 'y' = 2
wpsIdx 'g' = 3
wpsIdx 'b' = 4
wpsIdx 'v' = 5
wpsIdx  _  = error "invalid color"

dist :: Char -> Char -> Int
dist c t = (wpsIdx t - wpsIdx c - 1) `mod` length wps + 1

d2p1 :: String -> Int
d2p1 = go 'r' -- start on r
    where
        go _ [] = 0
        go c (t:ts) = dist c t + go t ts

-- Part 2 - rearrange colors to maximise distance

e2 :: String
e2 = "rybryb"
e3 :: String
e3 = "vrvbvg"

dists :: Char -> String -> [(Int, Char)]
dists c = map (\t -> (dist c t, t))

test :: String -> String
test = map snd . sortOn (Down . fst) . dists 'r'

d2p2 :: String -> Int
d2p2 = d2p1 . test

--------------------------------------------------------------------------------

day2 :: IO Int
day2 = d2p1 <$> day2Input

day2' :: IO Int
day2' = d2p2 <$> day2Input