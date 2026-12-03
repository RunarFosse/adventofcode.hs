import Data.Set as S

-- 1

type Map = [String]

findTrees :: Map -> Set (Int, Int)
findTrees map = S.fromList [(i, j) | (i, line) <- zip [0..] map, (j, c) <- zip [0..] line, c == '#']

countSquares :: Set (Int, Int) -> Int
countSquares trees = S.foldr countSquaresHelper 0 trees
                  where countSquaresHelper :: (Int, Int) -> Int -> Int
                        countSquaresHelper (y, x) r = r + (S.size . S.filter (makesSquare trees (y, x))) candidates
                                                where candidates = S.filter (\(y', x') -> y' == y && x' > x) trees

makesSquare :: Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Bool
makesSquare trees (y, x) (y', x') = S.member (y + distanceX, x - distanceY) trees && S.member (y' + distanceX, x' - distanceY) trees
                                  where distanceY = abs (y' - y)
                                        distanceX = abs (x' - x)

-- 2

countSquaresUnaligned :: [(Int, Int)] -> Set (Int, Int) -> Int
countSquaresUnaligned [] _ = 0
countSquaresUnaligned ((y, x):ts) trees = (S.size . S.filter (makesSquare trees (y, x))) candidates + countSquaresUnaligned ts (S.delete (y, x) trees)
                                        where candidates = S.filter ((> x) . snd) trees                 

main :: IO ()
main = do
        map <- lines <$> readFile "Day 3/3.txt"
        let trees = findTrees map
            squares = countSquares trees
            squaresUnaligned = countSquaresUnaligned (S.elems trees) trees
        putStrLn $ show squares
        putStrLn $ show squaresUnaligned
        