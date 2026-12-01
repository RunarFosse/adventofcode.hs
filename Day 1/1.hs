import Data.List
import Data.Ord

-- 1

countOccurrences :: [Int] -> [(Int, Int)]
countOccurrences ids = map (\id -> (head id, length id)) $ group (sort ids)

getMostOccurring :: Int -> [(Int, Int)] -> [Int]
getMostOccurring n occurrences = map fst $ take n (sortOn (Down . snd) occurrences)

-- 2

getLeastOccurring :: Int -> [(Int, Int)] -> [Int]
getLeastOccurring n occurrences = map fst $ take n (sortOn snd occurrences)

main :: IO ()
main = do
        ids <- map read <$> lines <$> readFile "Day 1/1.txt"
        let occurrences = countOccurrences ids
            threeMostOccurring = getMostOccurring 3 occurrences
            threeLeastOccurring = getLeastOccurring 3 occurrences
        putStrLn $ show $ product threeMostOccurring
        putStrLn $ show $ product threeLeastOccurring
        