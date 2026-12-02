import Data.Map as M hiding (map) 
import Data.List
import Data.Ord

-- 1

type Program = String
type Distances = Map (Char, Char) Int

precomputeDistances :: String -> Distances
precomputeDistances waypoints = M.fromList [((waypoint, target), let distance = j - i in if distance <= 0 then 6 + distance else distance) | (waypoint, i) <- zip waypoints [0..length waypoints], (target, j) <- zip waypoints [0..length waypoints]]

computeDistanceTraveled :: Char -> Program -> Distances -> Int
computeDistanceTraveled _ "" _ = 0
computeDistanceTraveled current (target:program) distances = distances ! (current, target) + computeDistanceTraveled target program distances

-- 2

countWaypoints :: Program -> Map Char Int
countWaypoints program = M.fromList $ map (\waypoints -> (head waypoints, length waypoints)) $ (group . sort) program

findLongestProgram :: Char -> Distances -> Map Char Int -> Program
findLongestProgram current distances waypoints | M.null waypoints = ""
                                               | otherwise = (replicate (waypoints ! target) target) ++ findLongestProgram target distances (M.delete target waypoints)
                                                where target = head $ sortOn (\waypoint -> Down $ distances ! (current, waypoint)) (M.keys waypoints)

main :: IO ()
main = do
        program <- readFile "Day 2/2.txt"
        let waypoints = "roygbv"
            distances = precomputeDistances waypoints
            traveled = computeDistanceTraveled 'r' program distances
            longestProgram = findLongestProgram 'r' distances (countWaypoints program)
            longestTraveled = computeDistanceTraveled 'r' longestProgram distances
        putStrLn $ show traveled
        putStrLn $ show longestTraveled
        