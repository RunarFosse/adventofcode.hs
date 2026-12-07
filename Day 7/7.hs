import Data.Char
import Data.List
import Data.Map as M hiding (filter, map, foldr, foldl', take, drop)
import Data.Set as S hiding (filter, map, foldr, foldl', take, drop)
import Control.Monad
import System.Process

-- 1

type Position = (Int, Int)
data Location = At Position | From Position String | Between String String | Extrapolated String String deriving (Show, Eq, Ord)

parseLocation :: [String] -> (String, Location)
parseLocation (name:"is":"at":position:[]) = (name, At (read x :: Int, read y :: Int))
                                        where x = takeWhile isDigit position
                                              y = (tail . dropWhile isDigit) position
parseLocation (name:"is":distance:"from":other:[]) = (name, From (read x :: Int, read y :: Int) other)
                                        where x = (takeWhile (\c -> isDigit c || c == '-') . filter (/='+')) distance
                                              y = (tail . dropWhile (\c -> isDigit c || c == '-') . filter (/='+')) distance
parseLocation (name:"is":"between":other1:"and":other2:[]) = (name, Between other1 other2)

computePosition :: String -> Map String Location -> Map String Position -> (Position, Map String Position)
computePosition target locations positions | M.member target positions = (positions M.! target, positions)
                                           | otherwise = case locations M.! target of
                                                            At position -> (position, M.insert target position positions)
                                                            From (dx, dy) other -> let ((x, y), newPositions) = computePosition other locations positions 
                                                                                       position = (x + dx, y + dy)
                                                                                   in (position, M.insert target position newPositions)
                                                            Between other1 other2 -> let ((x1, y1), newPositions1) = computePosition other1 locations positions 
                                                                                         ((x2, y2), newPositions2) = computePosition other2 locations newPositions1 
                                                                                         position = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
                                                                                     in  (position, M.insert target position newPositions2)

-- 2

extendLocations :: [(String, Location)] -> Map String [Location] -> Map String [Location]
extendLocations [] locations = fmap nub locations
extendLocations ((name, At position):remaining) locations = extendLocations remaining (M.insertWith (++) name [At position] locations)
extendLocations ((name, From (dx, dy) other):remaining) locations = extendLocations remaining (M.insertWith (++) name [From (dx, dy) other] $ M.insertWith (++) other [From (-dx, -dy) name] locations)
extendLocations ((name, Between other1 other2):remaining) locations = extendLocations remaining (M.insertWith (++) name [Between other1 other2] $ M.insertWith (++) other1 [Extrapolated name other2] $ M.insertWith (++) other2 [Extrapolated name other1] locations) 

computeLocationDependencies :: Map String [Location] -> (Map String [(String, Location)], Map (String, Location) Int)
computeLocationDependencies locations = (dependencies, indegrees)
                            where indegrees = M.fromList [((target, location), getInitialDegree location) | (target, locations') <- M.toList locations, location <- locations']
                                  dependencies = (foldl' (\r (target, locations') -> foldl' (\r' location -> foldl' (\r'' dependency -> M.insertWith (++) dependency [(target, location)] r'') r' (getDependencies location)) r locations') M.empty . M.toList) locations

getInitialDegree :: Location -> Int
getInitialDegree (At _) = 0
getInitialDegree (From _ _) = 1
getInitialDegree (Between _ _) = 2
getInitialDegree (Extrapolated _ _) = 2

getDependencies :: Location -> [String]
getDependencies (At _) = []
getDependencies (From _ other) = [other]
getDependencies (Between other1 other2) = [other1, other2]
getDependencies (Extrapolated middle other) = [middle, other]

computePossiblePositions :: [(String, Location)] -> Map String Position -> Map String [(String, Location)] -> Map (String, Location) Int -> Map String Position
computePossiblePositions [] positions _ _ = positions
computePossiblePositions ((current, location):queue) positions dependencies indegrees | M.member current positions = computePossiblePositions queue positions dependencies indegrees
                                                                                      | otherwise = computePossiblePositions newQueue (M.insert current position positions) dependencies newIndegrees
                                                where position = resolvePosition location positions
                                                      dependants = (M.findWithDefault [] current dependencies)
                                                      newIndegrees = foldl' (\r dependency -> M.adjust (subtract 1) dependency r) indegrees dependants
                                                      newQueue = filter ((== 0) . (M.!) newIndegrees) dependants ++ queue

resolvePosition :: Location -> Map String Position -> Position
resolvePosition (At position) _ = position
resolvePosition (From (dx, dy) other) positions = (x + dx, y + dy)
                                                where (x, y) = positions ! other
resolvePosition (Between other1 other2) positions = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
                                                  where (x1, y1) = positions ! other1
                                                        (x2, y2) = positions ! other2
resolvePosition (Extrapolated middle other) positions = (x1 + (x1 - x2), y1 + (y1 - y2))
                                                      where (x1, y1) = positions ! middle
                                                            (x2, y2) = positions ! other

generateSMT :: String -> Map String Position -> Map String [Location] -> String
generateSMT target positions locations = unlines [variables, positionContraints, locationConstraints, "(check-sat)", getTarget]
    where variables = unlines ["(declare-const x" ++ name ++ " Int) (declare-const y" ++ name ++ " Int)" | name <- M.keys locations]
          positionContraints = unlines ["(assert (and (= x" ++ name ++ " " ++ show x ++ ") (= y" ++ name ++ " " ++ show y ++ ")))" | (name, (x, y)) <- M.toList positions]
          locationConstraint :: String -> Location -> String
          locationConstraint name (From (dx, dy) other) = "(assert (= x" ++ name ++ "(+ x" ++ other ++ " " ++ show dx ++ "))) (assert (= y" ++ name ++ "(+ y" ++ other ++ " " ++ show dy ++ ")))"
          locationConstraint name (Between other1 other2) = "(assert (= x" ++ name ++ " (div (+ x" ++ other1 ++ " x" ++ other2 ++ ") 2))) (assert (= y" ++ name ++ " (div (+ y" ++ other1 ++ " y" ++ other2 ++ ") 2)))"
          locationConstraint name (Extrapolated middle other) = "(assert (= x" ++ name ++ " (+ x" ++ middle ++ " (- x" ++ middle ++ " x" ++ other ++ ")))) (assert (= y" ++ name ++ " (+ y" ++ middle ++ " (- y" ++ middle ++ " y" ++ other ++ "))))"
          locationConstraints = unlines [locationConstraint name location | (name, locations') <- M.toList locations, location <- locations', M.notMember name positions]
          getTarget = "(get-value (x" ++ target ++" y" ++ target ++ "))"

computePositionOf :: String -> Map String Position -> Map String [Location] -> IO Position
computePositionOf target positions locations = readCreateProcess (proc "z3" ["-in"]) input >>= (return . parseOutput)
                         where input = generateSMT target positions locations
                               parseOutput :: String -> Position
                               parseOutput output = let [x, y] = (map (read . takeWhile isDigit . last . words) . take 2 . drop 1 . lines) output in (x, y)

main :: IO ()
main = do
        locationList <- map (parseLocation . words) <$> lines <$> readFile "Day 7/7.txt"
        let (shovel, _) = computePosition "SHOVEL" (M.fromList locationList) M.empty
            locationsExtended = extendLocations locationList M.empty
            (dependencies, indegrees) = computeLocationDependencies locationsExtended
            sources = [(name, location) | (name, locations) <- M.toList locationsExtended, location <- locations, indegrees M.! (name, location) == 0]
            positions = computePossiblePositions sources M.empty dependencies indegrees
        barrel <- computePositionOf "X" positions locationsExtended
        putStrLn $ (tail . init . show) shovel
        putStrLn $ (tail . init . show) barrel
        