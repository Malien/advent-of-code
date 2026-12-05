import           Data.Char (digitToInt, isDigit)
import qualified Data.Set  as Set

main = readFile "in" >>= print . process

test = "[9] [*9] [/2] [1->9] [oct] [bksp]"

data Command = Digit Int | Mult Int | Div Int | Replace Int Int | Octal | Backspace

instance Show Command where
  show (Digit x)         = show x
  show (Mult x)          = '*' : show x
  show (Div x)           = '/' : show x
  show (Replace from to) = show from ++ "->" ++ show to
  show Octal             = "oct"
  show Backspace         = "bksp"

parse ('[':char:"]") | isDigit char = Digit $ digitToInt char
parse ('[':'*':char:"]") | isDigit char = Mult $ digitToInt char
parse ('[':'/':char:"]") | isDigit char = Div $ digitToInt char
parse ('[':from:'-':'>':to:"]") | isDigit from && isDigit to = Replace (digitToInt from) (digitToInt to)
parse "[oct]" = Octal
parse "[bksp]" = Backspace

perms selection = [[a, b, c] | a <- selection, b <- selection, c <- selection]

replaceDigit 0 to 0        = to
replaceDigit from to value = replaceDigit' 1 0 from to value
replaceDigit' mult acc from to 0     = acc
replaceDigit' mult acc from to value
  | x == from = replaceDigit' (mult * 10) (acc + mult * to) from to (value `div` 10)
  | otherwise = replaceDigit' (mult * 10) (acc + mult * x) from to (value `div` 10)
  where x = value `mod` 10

octal = octal' 1 0
octal' mult acc 0 = acc
octal' mult acc x = octal' (mult * 10) (acc + mult * (x `mod` 8))  (x `div` 8)

clamped to x | x > 9999  = to
             | otherwise = x

eval v (Digit x)         = clamped v $ v * 10 + x
eval v (Mult x)          = clamped v $ v * x
eval v (Div x)           = v `div` x
eval v (Replace from to) = replaceDigit from to v
eval v Octal             = clamped v $ octal v
eval v Backspace         = v `div` 10

search visited value keys = foldr recurse (Set.insert value visited) $ map (eval value) keys
  where evals = map (eval value) keys
        recurse x visited | x `Set.member` visited = visited
                          | otherwise              = search visited x keys

process = sum . search Set.empty 0 . map parse . words

