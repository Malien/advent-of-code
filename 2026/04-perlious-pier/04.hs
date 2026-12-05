{-# LANGUAGE QuasiQuotes #-}

import           Data.List         (find)
import           Data.Maybe        (fromJust)
import           Text.RawString.QQ (r)

main = readFile "in" >>= print . process

test = tail [r|
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
|]

colors = "roygbv"

nextPermSet suffix = map (:suffix) colors

allPossibleValues = concat $ drop 1 $ iterate (>>= nextPermSet ) [""]

fits ('?':target) (_:instructions) = fits target instructions
fits (a:target) (instr:instructions) | a == instr = fits target instructions
fits [] _ = True
fits _ _ = False

findSeq target = find (fits target . cycle) allPossibleValues

process = sum . map (length . fromJust . findSeq) . lines

