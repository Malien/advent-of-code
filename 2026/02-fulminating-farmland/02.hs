import qualified Data.Map as Map

main = readFile "in" >>= print . process

test = "obbvb"

field = cycle "oygbvr"

indexOf target xs = indexOf' 1 xs
  where indexOf' acc (x:xs) | target == x = (acc, xs)
                            | otherwise   = indexOf' (acc + 1) xs

walk (distanceSoFar, field) target = (distanceSoFar + distance, rest)
  where (distance, rest) = indexOf target field

process = fst . foldl walk (0 :: Int, field) . filter (/= '\n')

