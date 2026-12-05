import Data.Char
import Data.List
import Data.Set as S hiding (foldr, map, filter)

-- 1

data Button = Append Int | Multiply Int | Divide Int | Replace Int Int | Octal | Backspace deriving Show

parseButton :: String -> Button
parseButton ('[':a:"]") = Append (digitToInt a)
parseButton ('[':'*':a:"]") = Multiply (digitToInt a)
parseButton ('[':'/':a:"]") = Divide (digitToInt a)
parseButton ('[':a:'-':'>':b:"]") = Replace (digitToInt a) (digitToInt b)
parseButton "[oct]" = Octal
parseButton "[bksp]" = Backspace

compute :: [Button] -> Int -> Int
compute [] value = value
compute ((Append a):buttons) value = compute buttons (value * 10 + a)
compute ((Multiply a):buttons) value = compute buttons (value * a)
compute ((Divide a):buttons) value = compute buttons (value `div` a)
compute ((Replace a b):buttons) value = compute buttons (replaceDigits a b value)
compute (Octal:buttons) value = compute buttons (toOctal value)
compute (Backspace:buttons) value = compute buttons (value `div` 10)

replaceDigits :: Int -> Int -> Int -> Int
replaceDigits a b 0 = if a == 0 then b else 0
replaceDigits a b number = foldr (\d r -> r * 10 + (if d == a then b else d)) 0 (reverseDigitsOf number)
                         where reverseDigitsOf :: Int -> [Int]
                               reverseDigitsOf 0 = []
                               reverseDigitsOf number = number `mod` 10 : reverseDigitsOf (number `div` 10)

toOctal :: Int -> Int
toOctal 0 = 0
toOctal number = remainder + toOctal quotient * 10
               where (quotient, remainder) = divMod number 8

-- 2

computeAll :: [Button] -> [Int] -> Set Int -> Int
computeAll _ [] _ = 0
computeAll buttons values seen = sum values + computeAll buttons newValues newSeen
                               where newSeen = S.union (S.fromList values) seen
                                     results = [compute [button] value | button <- buttons, value <- values]
                                     newValues = (nub . filter (\value -> S.notMember value newSeen) . filter (< 10000)) results

main :: IO ()
main = do
        buttons <- map parseButton <$> words <$> readFile "Day 5/5.txt"
        let threeButtons = foldr (\presses r -> (sequence . replicate presses) buttons ++ r) [] [0..3]
            possibilities = (sum . nub . map (\buttons -> compute buttons 0)) threeButtons
            possibilitiesAll = computeAll buttons [0] S.empty
        putStrLn $ show possibilities
        putStrLn $ show possibilitiesAll
        