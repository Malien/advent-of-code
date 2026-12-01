{-# LANGUAGE QuasiQuotes #-}

import           Data.List         (sortBy)
import qualified Data.Map          as Map
import           Data.Ord          (Down (Down), comparing)
import           Text.RawString.QQ (r)

main = readFile "in" >>= print . process

test = drop 1 [r|
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
|]

process :: String -> Int
process
  = product
  . map fst
  . take 3
  . sortBy (comparing (Down . snd))
  . Map.toList
  . foldr (\x -> Map.insertWith (+) x 1) Map.empty
  . map read
  . lines

