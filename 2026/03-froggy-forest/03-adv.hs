{-# LANGUAGE QuasiQuotes #-}

import           Data.Array        (assocs, bounds, inRange, listArray, (!))
import           Text.RawString.QQ (r)

main = readFile "in" >>= print . process

-- test = tail [r|
-- #...#
-- .....
-- .....
-- .....
-- #...#
-- |]

-- test = tail [r|
-- .#...
-- ....#
-- .....
-- #....
-- ...#.
-- |]

-- test = tail [r|
-- #...#
-- .....
-- ..#.#
-- .....
-- #.#.#
-- |]

-- test = tail [r|
-- #..#..#
-- .......
-- .......
-- #..#..#
-- .......
-- .......
-- #..#..#
-- |]

-- test = tail [r|
-- ..#....
-- ....#..
-- .#....#
-- ...#...
-- #....#.
-- ..#....
-- ....#..
-- |]

test = tail [r|
#.###
.##.#
##.##
.#.#.
.##.#
|]

-- test = tail [r|
-- #####
-- #####
-- #####
-- #####
-- #####
-- |]

asGrid input = listArray ((1, 1), bounds) $ map (== '#') $ filter (/= '\n') input
  where lanes  = lines input
        bounds = (length lanes, length $ head lanes)

process input = length
  [ (p1, p2, p3, p4)
  | p1@(y1, x1) <- points
  , p2@(y2, x2) <- points
  , x1 < x2, y1 <= y2
  , let dx = x2 - x1
  , let dy = y2 - y1

  , let p3 = (y2+dx, x2-dy)
  , inRange (bounds grid) p3, grid ! p3
  , let p4 = (y1+dx, x1-dy)
  , inRange (bounds grid) p4, grid ! p4
  ]
  where grid = asGrid input
        points = [p | (p, v) <- assocs grid, v]

