{-# LANGUAGE QuasiQuotes #-}

import           Control.Monad     (join)
import           Data.Array        (bounds, elems, listArray, (!), (//))
import           Data.List         (find)
import           Data.Maybe        (isJust, mapMaybe)
import           Text.RawString.QQ (r)

main = readFile "in" >>= print . process

test = tail [r|
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
|]

colors = "roygbv"

prefixes (first:rest) = scanl (\acc x -> acc ++ [x]) [first] rest

fitment xs needle = fitment' indexed needleArray
  where needleArray = listArray (0, length needle - 1) needle
        indexed     = zip xs (cycle [0..length needle - 1])

fitment' [] needle = Just $ elems needle
fitment' ((target, idx):rest) needle
  | target == '?'          = fitment' rest needle
  | target == needle ! idx = fitment' rest needle
  | needle ! idx == '?'    = fitment' rest $ needle // [(idx, target)]
  | otherwise              = Nothing

findSeq target = head $ mapMaybe (fitment target) $ prefixes target

process = length . findSeq . filter (/= '\n')

