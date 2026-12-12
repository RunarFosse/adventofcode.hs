import Data.Map (Map)
import Data.Set (Set)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Array.Unboxed
import Prelude hiding (Left, Right)
import Data.Maybe

-- 1

type Position = (Int, Int)
type Room = (UArray Position Char, UArray Position Char)
type Schematic = Map Char Room

data Direction = Up | Down | Left | Right deriving (Show, Ord, Eq)

parseSchematic :: [String] -> Schematic
parseSchematic [] = M.empty
parseSchematic ("":lines) = parseSchematic lines
parseSchematic lines = M.insert name (recursiveArray, mundaneArray) $ parseSchematic (drop (2 * m + 3) lines)
    where name = ((!! 1) . last . words . head) lines
          recursive = (takeWhile (not . null) . drop 2) lines
          mundane = (takeWhile (not . null) . drop (3 + length recursive)) lines
          (m, n) = (length recursive, (length . head) recursive)
          recursiveArray = listArray ((0, 0), (m - 1, n - 1)) (concat recursive)
          mundaneArray = listArray ((0, 0), (m - 1, n - 1)) (concat mundane)

moveDirection :: Position -> Direction -> Position
moveDirection (y, x) Up = (y - 1, x)
moveDirection (y, x) Down = (y + 1, x)
moveDirection (y, x) Left = (y, x - 1)
moveDirection (y, x) Right = (y, x + 1)

complementDirection :: Direction -> Direction
complementDirection Up = Down
complementDirection Down = Up
complementDirection Left = Right
complementDirection Right = Left

inBounds :: Position -> Position -> Bool
inBounds (y, x) (m, n) = y >= 0 && y <= m && x >= 0 && x <= n

crossMundane :: Direction -> Direction -> UArray Position Char -> Maybe Int
crossMundane entry exit mundane = traverseMundane [(start, 0)] S.empty
    where (_, (m, n)) = bounds mundane
          getOpening :: Direction -> Position
          getOpening Up = (0, (n + 1) `div` 2)
          getOpening Down = (m, (n + 1) `div` 2)
          getOpening Left = ((m + 1) `div` 2, 0)
          getOpening Right = ((m + 1) `div` 2, n)
          (start, end) = (getOpening entry, getOpening exit)
          traverseMundane :: [(Position, Int)] -> Set Position -> Maybe Int
          traverseMundane [] _ = Nothing
          traverseMundane ((position, steps):queue) seen | position == end = Just steps
                                                         | S.member position seen = traverseMundane queue seen
                                                         | otherwise = traverseMundane (queue ++ neighbours) (S.insert position seen)
                where neighbours = [(neighbour, steps + 1) | direction <- [Up, Down, Left, Right], let neighbour = moveDirection position direction, inBounds neighbour (m, n) && mundane ! neighbour == '.' && S.notMember neighbour seen]

crossRoom :: Char -> Int -> Direction -> Direction -> Schematic -> Int
crossRoom name recursions from to schematic = case opt M.! (name, (recursions + 1), from, to) of
                                                   Just steps -> steps
                                                   Nothing -> error $ "There is no path in room " ++ show name ++ " from " ++ show from ++ " to " ++ show to ++ "!"
    where opt = M.fromList [((name, recursion, entry, exit), crossRoomRecursive name recursion entry exit) | name <- M.keys schematic, recursion <- [0..recursions + 1], entry <- [Up, Down, Left, Right], exit <- [Up, Down, Left, Right]]
          crossRoomRecursive :: Char -> Int -> Direction -> Direction -> Maybe Int
          crossRoomRecursive name 0 entry exit = crossMundane entry exit (snd $ schematic M.! name)
          crossRoomRecursive name recursion entry exit | entry == exit = Just 0
                                                       | otherwise = traverseRecursive (S.fromList [(0, start, complementDirection entry) | start <- starts]) S.empty
                where recursive = fst $ schematic M.! name
                      (_, (m, n)) = bounds recursive
                      getOpenings :: Direction -> [Position]
                      getOpenings Up = zip (repeat 0) [0..n]
                      getOpenings Down = zip (repeat m) [0..n]
                      getOpenings Left = zip [0..m] (repeat 0)
                      getOpenings Right = zip [0..m] (repeat n)
                      (starts, ends) = (getOpenings entry, (map (flip moveDirection exit) . getOpenings) exit)
                      traverseRecursive :: Set (Int, Position, Direction) -> Set (Position, Direction) -> Maybe Int
                      traverseRecursive queue seen = case S.minView queue of
                            Nothing -> Nothing
                            Just ((steps, position, direction), queue') | elem position ends -> Just (steps - 1)
                                                                        | (not . inBounds position) (m, n) || S.member (position, direction) seen -> traverseRecursive queue' seen
                                                                        | otherwise -> traverseRecursive queue'' seen'
                                where neighbours = mapMaybe traverse [Up, Down, Left, Right]
                                      seen' = S.insert (position, direction) seen
                                      queue'' = foldr S.insert queue' neighbours
                                      traverse :: Direction -> Maybe (Int, Position, Direction)
                                      traverse direction' = do
                                            distance <- opt M.! (recursive ! position, recursion - 1, complementDirection direction, direction')
                                            let neighbour = moveDirection position direction'
                                            if S.member (neighbour, direction') seen'
                                                then Nothing
                                                else Just (steps + distance + 1, neighbour, direction')

-- 2

-- Merry Christmas!

main :: IO ()
main = do
        schematic <- parseSchematic <$> lines <$> readFile "Day 12/12.txt"
        let distance = crossRoom 'T' 8 Left Right schematic
        putStrLn $ show distance
        