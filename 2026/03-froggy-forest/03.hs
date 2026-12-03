{-# LANGUAGE QuasiQuotes #-}

import           Data.Array        (assocs, bounds, inRange, listArray, (!))
import           Text.RawString.QQ (r)

main = readFile "in" >>= print . process

-- test = tail [r|
-- #.###
-- .##.#
-- ##.##
-- .#.#.
-- .##.#
-- |]

-- test = tail [r|
-- #...#
-- .....
-- ..#.#
-- .....
-- #.#.#
-- |]

test = tail [r|
#####
#####
#####
#####
#####
|]

asGrid input = listArray ((1, 1), bounds) $ map (== '#') $ filter (/= '\n') input
  where lanes  = lines input
        bounds = (length lanes, length $ head lanes)

horizontalCandidates (sy, sx) arr = [x | x <- [sx + 1 .. width], arr ! (sy, x)]
  where (_, (_, width)) = bounds arr

process input = length
  [ (x1, y1, x2, y2)
  | ((y1, x1), xvalue) <- assocs grid, xvalue
  , x2 <- horizontalCandidates (y1, x1) grid
  , let dist = x2 - x1
  , let y2 = y1 + dist
  , y2 <= (fst $ snd $ bounds grid)
  , grid ! (y2, x1)
  , grid ! (y2, x2)
  ]
  where grid = asGrid input

