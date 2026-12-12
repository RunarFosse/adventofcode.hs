import Data.Array.Unboxed
import Data.Set as S hiding (filter, map, null, foldr)
import qualified Data.Map as M

-- 1

type Position = (Int, Int)
type Map = UArray Position Char

parseMap :: [String] -> Map
parseMap lines = listArray ((0, 0), (length lines - 1, (length . head) lines - 1)) [c | line <- reverse lines, c <- line]

parseMaps :: [String] -> [String] -> [Map]
parseMaps [] current = [parseMap current]
parseMaps ("":lines) current = parseMap current : parseMaps lines []
parseMaps (line:lines) current = parseMaps lines (line:current)

getRobotsToShelter :: Map -> [String]
getRobotsToShelter map' = map (snd . (\robot -> findShelter robot map' S.empty)) robots
                where robots = (filter ((== '@') . (map' ! )) . indices) map'

findShelter :: Position -> Map -> Set Position -> (Bool, String)
findShelter position@(y, x) map' seen | map' ! position == 'S' = (True, "")
                                      | null possibleShelters = (False, "")
                                      | otherwise = head possibleShelters
                    where directions = zip "DURL" [(y + 1, x), (y - 1, x), (y, x + 1), (y, x - 1)]
                          possibleShelters = [(result, direction : instructions) | (direction, neighbour) <- directions, let (result, instructions) = findShelter neighbour map' (S.insert position seen), map' ! neighbour /= '#' && S.notMember neighbour seen && result]

-- 2

getRobotsToShelterTogether :: Map -> Int
getRobotsToShelterTogether map' = findShelterTogether queue map' distances S.empty
                where robots = (filter ((== '@') . (map' ! )) . indices) map'
                      shelters = (filter ((== 'S') . (map' ! )) . indices) map'
                      computeDistances :: [(Position, Int)] -> M.Map Position Int -> M.Map Position Int
                      computeDistances [] seen = seen
                      computeDistances ((position@(y, x), steps):queue) seen | M.member position seen = computeDistances queue seen
                                                                             | otherwise = computeDistances queue' (M.insert position steps seen)
                            where queue' = queue ++ [(neighbour, steps + 1) | neighbour <- [(y + 1, x), (y - 1, x), (y, x + 1), (y, x - 1)], map' ! neighbour /= '#']
                      distances = computeDistances (zip shelters (repeat 0)) M.empty
                      maxDistance = maximumDistanceFromShelter distances robots
                      queue = S.fromList [(maxDistance, maxDistance, robots)]

maximumDistanceFromShelter :: M.Map Position Int -> [Position] -> Int
maximumDistanceFromShelter distances = maximum . map (distances M.!)

findShelterTogether :: Set (Int, Int, [Position]) -> Map -> M.Map Position Int -> Set [Position] -> Int
findShelterTogether queue map' distances seen = case S.minView queue of
                Nothing -> error "The robots cannot find shelter together!"
                Just ((fScore, hScore, robots), queue') | hScore == 0 -> instructions
                                                        | S.member robots seen -> findShelterTogether queue' map' distances seen
                                                        | otherwise -> findShelterTogether queue'' map' distances (S.insert robots seen)
                    where instructions = fScore - hScore
                          neighbours = [(instructions + 1 + hScore', hScore', robots') | (dy, dx) <- [(1, 0), (-1, 0), (0, 1), (0, -1)], let robots' = map (\(y, x) -> if map' ! (y + dy, x + dx) /= '#' then (y + dy, x + dx) else (y, x)) robots, let hScore' = maximumDistanceFromShelter distances robots', robots' /= robots && S.notMember robots' seen]
                          queue'' = foldr S.insert queue' neighbours

main :: IO ()
main = do
        maps <- (flip parseMaps []) <$> lines <$> readFile "Day 10/10.txt"
        let instructions = map (map length . getRobotsToShelter) maps
            interference = (foldr (*) 1 . map sum) instructions
            instructionsTogether = map getRobotsToShelterTogether maps
            interferenceTogether = foldr (*) 1 instructionsTogether
        putStrLn $ show interference
        putStrLn $ show interferenceTogether
        