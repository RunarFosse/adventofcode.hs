import Data.Char
import Data.List
import Data.Map as M hiding (map, foldl', foldr, drop, take)
import Data.Set as S hiding (map, foldl', foldr, drop, take)
import System.Process

-- 1

type Graph = Map Int [Int]

parseGraph :: [String] -> Graph
parseGraph [] = M.empty
parseGraph (line:lines) = nodeInsert $ neighboursInsert $ parseGraph lines
                        where splitOn :: Char -> String -> [String]
                              splitOn _ [] = [""]
                              splitOn splitter (c:cs) | c == splitter = "" : rest
                                                      | otherwise = [c : head rest] ++ tail rest
                                                      where rest = splitOn splitter cs
                              [light, connections] = splitOn '-' line
                              node = read light :: Int
                              neighbours = map (\neighbour -> read neighbour :: Int) $ splitOn ',' connections
                              nodeInsert :: Graph -> Graph
                              nodeInsert = M.insertWith (++) node neighbours
                              neighboursInsert :: Graph -> Graph
                              neighboursInsert graph = foldl' (\r neighbour -> M.insertWith (++) neighbour [node] r) graph neighbours

findCenter :: Graph -> (Int, [Int])
findCenter graph = (last $ sortTopological degrees graph corners, corners)
                where initialDegrees = fmap length graph
                      corners = (map fst . takeWhile ((== 2) . snd) . sortOn snd . M.toList) initialDegrees
                      degrees = foldr (\corner r -> M.delete corner r) initialDegrees corners

sortTopological :: Map Int Int -> Graph -> [Int] -> [Int]
sortTopological degrees _ [] = []
sortTopological degrees graph (node:queue) = node : sortTopological newDegrees graph (queue ++ newCorners)
                                           where popOrDecrement :: Int -> (Map Int Int, [Int]) -> (Map Int Int, [Int]) 
                                                 popOrDecrement neighbour (rDegrees, rCorners) | M.notMember neighbour rDegrees = (rDegrees, rCorners)
                                                                                               | rDegrees M.! neighbour > 3 = (M.adjust ((-) 1) neighbour rDegrees, rCorners)
                                                                                               | otherwise = (M.delete neighbour rDegrees, neighbour : rCorners)
                                                 (newDegrees, newCorners) = foldr popOrDecrement (degrees, []) (graph M.! node)

-- 2

findDistanceTo :: Int -> Graph -> [(Int, Int)] -> Set Int -> Int
findDistanceTo target graph ((node, steps):queue) seen | node == target = steps
                                                       | S.member node seen = findDistanceTo target graph queue seen
                                                       | otherwise = findDistanceTo target graph newQueue (S.insert node seen)
                                                  where newQueue = queue ++ (map (\neighbour -> (neighbour, steps + 1)) $ graph M.! node)

generateSMT :: Int -> Graph -> [(Int, (Int, Int))] -> [(Int, Int, Int)] -> String
generateSMT target graph coordinates distances = unlines [variables, coordinateConstraints, distinctConstraints, distanceConstraints, "(check-sat)", getTarget]
    where nodes = (nub . foldr (\(from, to, _) r -> from:to:r) []) distances
          variables = unlines ["(declare-const x" ++ show node ++ " Int) (declare-const y" ++ show node ++ " Int)" | node <- nodes]
          coordinateConstraints = unlines ["(assert (and (= x" ++ show node ++ " " ++ show x ++ ") (= y" ++ show node ++ " " ++ show y ++ ")))" | (node, (y, x)) <- coordinates]
          distinctConstraints = unlines ["(assert (or (not (= x" ++ show node1 ++ " x" ++ show node2 ++ ")) (not (= y" ++ show node1 ++ " y" ++ show node2 ++ "))))" | node1 <- nodes, node2 <- nodes, node1 < node2]
          distanceConstraints = unlines ["(assert (= (+ (abs (- x" ++ show from ++ " x" ++ show to ++")) (abs (- y" ++ show from ++ " y" ++ show to ++ "))) " ++ show distance ++ "))" | (from, to, distance) <- distances]
          getTarget = "(get-value (y" ++ show target ++" x" ++ show target ++ "))"

computeCoordinatesOf :: Int -> [Int] -> Graph -> [(Int, (Int, Int))] -> IO String
computeCoordinatesOf target corners graph coordinates = readCreateProcess (proc "z3" ["-in"]) input >>= (return . parseOutput)
                         where distancesToTarget = map (\node -> (target, node, findDistanceTo target graph [(node, 0)] S.empty)) $ map fst coordinates
                               distancesToCorners = map (\[node, corner] -> (node, corner, findDistanceTo corner graph [(node, 0)] S.empty)) $ sequence [map fst coordinates, corners]
                               distanceFromTargetToCorners = map (\corner -> (target, corner, findDistanceTo target graph [(corner, 0)] S.empty)) $ corners
                               distances = distancesToTarget ++ distancesToCorners ++ distanceFromTargetToCorners
                               input = generateSMT target graph coordinates distances
                               parseOutput :: String -> String
                               parseOutput = (intercalate "," . map (takeWhile isDigit . last . words) . take 2 . drop 1 . lines)

main :: IO ()
main = do
        graph <- parseGraph <$> lines <$> readFile "Day 6/6.txt"
        let (center, corners) = findCenter graph
        coordinates <- computeCoordinatesOf 2026 corners graph [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]
        putStrLn $ show center
        putStrLn coordinates
        