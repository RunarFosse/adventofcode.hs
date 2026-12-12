import Data.List
import Data.Function
import Data.Maybe
import Data.Tuple

-- 1

type Instruction = Int -> Int
type Predicate = Int -> Bool
type Program = [Instruction]

parseInstruction :: String -> Instruction
parseInstruction line = instruction
            where (left : operator : right : predicate) = drop 2 (words line)
                  operation = if operator == "+" then (+) else (-)
                  predicate' = parsePredicate predicate
                  instruction :: Instruction
                  instruction acc | not (predicate' acc) = acc
                                  | otherwise = operation (parseValue left acc) (parseValue right acc)

parsePredicate :: [String] -> Predicate
parsePredicate [] = const True
parsePredicate predicate | comparator == "<" = (< threshold)
                         | otherwise = (> threshold)
            where [comparator, value] = drop 2 predicate
                  threshold = read value :: Int

parseValue :: String -> Int -> Int
parseValue "acc" acc = acc
parseValue value _ = read value :: Int

runProgram :: Int -> Program -> Int
runProgram acc program = foldl' (&) acc program

-- 2

data InvertibleInstruction = Positive Int | Negative Int deriving Show
data InvertiblePredicate = Always | LessThan Int | GreaterThan Int deriving Show
type InvertibleProgram = [(InvertibleInstruction, InvertiblePredicate)]
type Interval = (Int, Int)

parseInvertibleInstruction :: String -> (InvertibleInstruction, InvertiblePredicate)
parseInvertibleInstruction line = (instruction, predicate')
            where (left : operator : right : predicate) = drop 2 (words line)
                  predicate' = parseInvertiblePredicate predicate
                  instruction = case left of
                    "acc" | operator == "-" -> Positive (negate value)
                          | otherwise -> Positive value
                          where value = read right :: Int
                    _ | operator == "-" -> Negative value
                      | otherwise -> Positive value
                      where value = read left :: Int

parseInvertiblePredicate :: [String] -> InvertiblePredicate
parseInvertiblePredicate [] = Always
parseInvertiblePredicate predicate | comparator == "<" = LessThan threshold
                                   | otherwise = GreaterThan threshold
            where [comparator, value] = drop 2 predicate
                  threshold = read value :: Int

invertInstruction :: [Interval] -> (InvertibleInstruction, InvertiblePredicate) -> [Interval]
invertInstruction intervals (invertibleInstruction, invertiblePredicate) = (mergeIntervals . sort) intervalsInferred
            where invertInstructionHelper :: (Maybe Interval, Maybe Interval) -> [Interval]
                  invertInstructionHelper (intervalTrue, intervalFalse) = intervalApplied ++ intervalDirect
                        where inferInput :: Interval -> Interval
                              inferInput (from, to) = case invertibleInstruction of
                                    Positive value -> (from - value, to - value)
                                    Negative value -> (value - to, value - from)
                              intervalDirect = maybeToList intervalFalse
                              intervalApplied = (mapMaybe fst . map (flip splitInterval invertiblePredicate . inferInput) . concat) [maybeToList intervalTrue, intervalDirect]
                  intervalsInferred = concatMap (invertInstructionHelper . flip splitInterval invertiblePredicate) intervals

splitInterval :: Interval -> InvertiblePredicate -> (Maybe Interval, Maybe Interval)
splitInterval interval Always = (Just interval, Nothing)
splitInterval interval@(from, to) (LessThan threshold) | to < threshold = (Just interval, Nothing)
                                                       | from >= threshold = (Nothing, Just interval)
                                                       | otherwise = (Just (from, max from (threshold - 1)), Just (max from threshold, to))
splitInterval interval@(from, to) (GreaterThan threshold) | from > threshold = (Just interval, Nothing)
                                                          | to <= threshold = (Nothing, Just interval)
                                                          | otherwise = (Just (max from (threshold + 1), to), Just (from, min to threshold))

mergeIntervals :: [Interval] -> [Interval]
mergeIntervals [] = []
mergeIntervals [interval] = [interval]
mergeIntervals (interval1@(from1, to1):interval2@(from2, to2):intervals) | to1 + 1 >= from2 = mergeIntervals ((from1, to2):intervals)
                                                                         | otherwise = interval1 : mergeIntervals (interval2:intervals)
                                                          
invertProgram :: Int -> InvertibleProgram -> [Interval]
invertProgram acc invertibleProgram = (foldl' invertInstruction [(acc, acc)] . reverse) invertibleProgram

countLocationIDs :: [Interval] -> Int
countLocationIDs = foldl' (\r (from, to) -> r + (to - from + 1)) 0

main :: IO ()
main = do
        file <- readFile "Day 11/11.txt"
        let program = (map parseInstruction . lines) file
            locationID = runProgram 2026 program
            invertibleProgram = (map parseInvertibleInstruction . lines) file
            locationIDs = (countLocationIDs . invertProgram 2026) invertibleProgram
        putStrLn $ show locationID
        putStrLn $ show locationIDs
        