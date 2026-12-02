import qualified Data.Map as Map

main = readFile "in" >>= print . process

test = "roygbvroygbvroygbv"

data Waypoint = Orange | Yellow | Green | Blue | Violet | Red deriving (Eq, Ord, Enum)

parse 'r' = Red
parse 'o' = Orange
parse 'y' = Yellow
parse 'g' = Green
parse 'b' = Blue
parse 'v' = Violet

field = cycle [Orange .. Red]

indexOf target xs = indexOf' 1 xs
  where indexOf' acc (x:xs) | target == x = (acc, xs)
                            | otherwise   = indexOf' (acc + 1) xs

walk (distanceSoFar, field) target = (distanceSoFar + distance, rest)
  where (distance, rest) = indexOf target field

eval = fst . foldl walk (0, field)

freq = foldr (\x -> Map.insertWith (+) x 1) Map.empty

rearrange freqs
  | Map.null freqs = []
  | otherwise = (take count $ repeat target) ++ rearrange rest
  where ((target, count), rest) = Map.deleteFindMax freqs

process = eval . rearrange . freq . map parse . filter (/= '\n')

