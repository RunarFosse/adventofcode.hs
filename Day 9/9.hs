import Control.Monad
import Data.Array.Unboxed
import Data.Array.ST
import Data.List
import Control.Monad.ST

-- 1

type Position = (Int, Int)
type Board = UArray Position Char

parseBoard :: String -> Board
parseBoard file = listArray ((0, 0), (m, n)) [c | (i, line) <- zip [0..] (lines file), (j, c) <- zip [0..] line]
                where (m, n) = ((subtract 1 . length . lines) file, (subtract 1 . length . head . lines) file)

computeDegrees :: Position -> Board -> (Int, Int)
computeDegrees position board = (length freeConnections, length tracedConnections)
                        where connections = getPossibleConnections position board (board ! position)
                              freeConnections = filter ((== '.') . (board !)) connections
                              tracedConnections = filter ((/= '.') . (board !)) connections

getNeighbours :: Position -> Board -> [Position]
getNeighbours (i, j) board = [(i', j') | (i', j') <- [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)], i' >= 0 && i' <= m && j' >= 0 && j' <= n && board ! (i', j') /= '#']
                        where (_, (m, n)) = bounds board

getPossibleConnections :: Position -> Board -> Char -> [Position]
getPossibleConnections (i, j) _ '|' = [(i + 1, j), (i - 1, j)]
getPossibleConnections (i, j) _ '-' = [(i, j + 1), (i, j - 1)]
getPossibleConnections (i, j) _ 'F' = [(i + 1, j), (i, j + 1)]
getPossibleConnections (i, j) _ '7' = [(i + 1, j), (i, j - 1)]
getPossibleConnections (i, j) _ 'L' = [(i - 1, j), (i, j + 1)]
getPossibleConnections (i, j) _ 'J' = [(i - 1, j), (i, j - 1)]
getPossibleConnections _ _ '#' = []
getPossibleConnections position board '.' = [neighbour | neighbour <- getNeighbours position board, canConnect neighbour]
                        where canConnect :: Position -> Bool
                              canConnect neighbour = (board ! neighbour) == '.' || elem position (getPossibleConnections neighbour board (board ! neighbour))

inferConnection :: [Position] -> Char
inferConnection [(1, 0), (-1, 0)] = '|'
inferConnection [(0, 1), (0, -1)] = '-'
inferConnection [(1, 0), (0, 1)] = 'F'
inferConnection [(1, 0), (0, -1)] = '7'
inferConnection [(0, 1), (-1, 0)] = 'L'
inferConnection [(0, -1), (-1, 0)] = 'J'

difference :: Position -> Position -> Position
difference (i1, j1) (i2, j2) = (i2 - i1, j2 - j1)

fixBoard :: Board -> Board
fixBoard board | null fixablePositions = board
               | otherwise = fixBoard (board // inferredConnections)
                where fixablePositions = (filter (flip isFixable board) . indices) board
                      inferredConnections = map (\position -> (position, inferConnection [difference position neighbour | neighbour <- selectBestConnections position])) fixablePositions
                      selectBestConnections :: Position -> [Position]
                      selectBestConnections position = (reverse . sort . take 2) (tracedConnections ++ freeConnections)
                                            where possibleConnections = getPossibleConnections position board (board ! position)
                                                  freeConnections = filter ((== '.') . (board !)) possibleConnections
                                                  tracedConnections = filter ((/= '.') . (board !)) possibleConnections

isFixable :: Position -> Board -> Bool
isFixable position board | board ! position /= '.' = False
                         | tracedDegrees == 2 = True
                         | otherwise = freeDegrees + tracedDegrees == 2
                         where (freeDegrees, tracedDegrees) = computeDegrees position board

computePrintTime :: Board -> Int
computePrintTime board = foldl (\r ((i, j), c) -> r + (1 + i + j * 1000) * basePrintTime c) 0 (assocs board)

basePrintTime :: Char -> Int
basePrintTime '|' = 2
basePrintTime '-' = 3
basePrintTime 'F' = 5
basePrintTime '7' = 7
basePrintTime 'L' = 11
basePrintTime 'J' = 13
basePrintTime _ = 0

-- 2

type MutableBoard s = STUArray s Position Char

connectBoard :: Board -> Board
connectBoard board = runSTUArray $ do
            mutableBoard <- thaw board
            _ <- searchCells start mutableBoard freePositions usableCells
            return mutableBoard
            where freePositions = (map fst . filter ((== '.') . snd) . assocs) board
                  start = (fst . head . filter (flip notElem ['.', '#']. snd) . assocs) board
                  usableCells = (length . filter (/= '#') . elems) board

searchCells :: forall s. Position -> MutableBoard s -> [Position] -> Int -> ST s Bool
searchCells start mutableBoard freePositions usableCells = do
            bestPosition <- selectBestPosition freePositions Nothing
            case bestPosition of
                  Nothing -> loopAllowed start mutableBoard usableCells
                  Just (position, choices) -> anyM (tryConnection position) choices

            where selectBestPosition :: [Position] -> Maybe (Position, [[Position]]) -> ST s (Maybe (Position, [[Position]]))
                  selectBestPosition [] bestPosition = return bestPosition
                  selectBestPosition (position:positions) bestPosition = do
                        cell <- readArray mutableBoard position
                        if cell /= '.'
                            then selectBestPosition positions bestPosition
                            else do
                                  possibleConnections <- getPossibleConnectionsMutable position mutableBoard '.'
                                  tracedConnections <- filterM (\neighbour -> (/= '.') <$> readArray mutableBoard neighbour) possibleConnections
                                  let choices = [[a, b] | (a:rest) <- tails possibleConnections, b <- rest, all (`elem` [a, b]) tracedConnections]

                                  if length choices <= 2
                                      then return (Just (position, choices))
                                      else case bestPosition of
                                               Just (_, oldChoices) | length oldChoices <= length choices -> selectBestPosition positions bestPosition
                                               _ -> selectBestPosition positions (Just (position, choices))
                  tryConnection :: Position -> [Position] -> ST s Bool
                  tryConnection position connections = do
                        let directions = (reverse . sort . map (difference position)) connections
                        writeArray mutableBoard position (inferConnection directions)

                        neighbours <- getNeighboursMutable position mutableBoard
                        allowed <- loopAllowed position mutableBoard usableCells
                        (valid, fixedPositions) <- if allowed
                                                       then fixBoardMutable mutableBoard neighbours usableCells
                                                       else return (False, [])
                        
                        solved <- if valid
                                      then searchCells start mutableBoard freePositions usableCells
                                      else return False
                        if solved
                            then return True
                            else do
                                  mapM_ (\position -> writeArray mutableBoard position '.') fixedPositions
                                  writeArray mutableBoard position '.'
                                  return False

loopAllowed :: forall s. Position -> MutableBoard s -> Int -> ST s Bool
loopAllowed start mutableBoard usableCells = do
            cell <- readArray mutableBoard start
            possibleConnections <- getPossibleConnectionsMutable start mutableBoard cell
            cells <- mapM (readArray mutableBoard) possibleConnections
            if any (== '.') cells
                then return True
                else traverse start (head possibleConnections) 1
            where traverse :: Position -> Position -> Int -> ST s Bool
                  traverse last position visited | position == start = return (visited == usableCells)
                                                 | visited >= usableCells = return False
                                                 | otherwise = do
                                                      cell <- readArray mutableBoard position
                                                      if cell == '.'
                                                          then return True
                                                          else do
                                                                possibleConnections <- getPossibleConnectionsMutable position mutableBoard cell
                                                                if notElem last possibleConnections
                                                                    then return False
                                                                    else traverse position ((head . filter (/= last)) possibleConnections) (visited + 1)

                              
getPossibleConnectionsMutable :: forall s. Position -> MutableBoard s -> Char -> ST s [Position]
getPossibleConnectionsMutable (i, j) _ '|' = return [(i + 1, j), (i - 1, j)]
getPossibleConnectionsMutable (i, j) _ '-' = return [(i, j + 1), (i, j - 1)]
getPossibleConnectionsMutable (i, j) _ 'F' = return [(i + 1, j), (i, j + 1)]
getPossibleConnectionsMutable (i, j) _ '7' = return [(i + 1, j), (i, j - 1)]
getPossibleConnectionsMutable (i, j) _ 'L' = return [(i - 1, j), (i, j + 1)]
getPossibleConnectionsMutable (i, j) _ 'J' = return [(i - 1, j), (i, j - 1)]
getPossibleConnectionsMutable _ _ '#' = return []
getPossibleConnectionsMutable position mutableBoard '.' = do
                    neighbours <- getNeighboursMutable position mutableBoard
                    filterM canConnect neighbours
                    where canConnect :: Position -> ST s Bool
                          canConnect neighbour = do
                            cell <- readArray mutableBoard neighbour
                            if cell == '.'
                                then return True
                                else do 
                                    possibleNeighbourConnections <- getPossibleConnectionsMutable neighbour mutableBoard cell
                                    return (elem position possibleNeighbourConnections)

getNeighboursMutable :: forall s. Position -> MutableBoard s -> ST s [Position]
getNeighboursMutable (i, j) mutableBoard = do 
                    bounds <- getBounds mutableBoard
                    filterM (isValid bounds) [(i + 1, j), (i - 1, j), (i, j + 1), (i, j - 1)]
                    where isValid :: (Position, Position) -> Position -> ST s Bool
                          isValid bounds position | not (inRange bounds position) = return False
                                                  | otherwise = do
                                                     cell <- readArray mutableBoard position
                                                     return (cell /= '#')

fixBoardMutable :: forall s. MutableBoard s -> [Position] -> Int -> ST s (Bool, [Position])
fixBoardMutable mutableBoard possibleFixes usableCells = fixBoardMutableHelper possibleFixes []
            where fixBoardMutableHelper :: [Position] -> [Position] -> ST s (Bool, [Position])
                  fixBoardMutableHelper [] fixedPositions = return (True, fixedPositions)
                  fixBoardMutableHelper (position:queue) fixedPositions = do
                              cell <- readArray mutableBoard position
                              if cell /= '.'
                                  then fixBoardMutableHelper queue fixedPositions
                                  else do
                                        possibleConnections <- getPossibleConnectionsMutable position mutableBoard '.'
                                        tracedConnections <- filterM (\neighbour -> (/= '.') <$> readArray mutableBoard neighbour) possibleConnections
                                        
                                        if (length possibleConnections) < 2 || (length tracedConnections) > 2
                                            then return (False, fixedPositions)
                                            else if (length possibleConnections) == 2 || (length tracedConnections) == 2
                                                     then do
                                                           let bestConnections = if (length tracedConnections) == 2 then tracedConnections else possibleConnections
                                                               directions = (reverse . sort . map (difference position)) bestConnections
                                                           
                                                           writeArray mutableBoard position (inferConnection directions)
                                                           allowed <- loopAllowed position mutableBoard usableCells
                                                           if not allowed
                                                               then return (False, position : fixedPositions)
                                                               else do
                                                                     neighbours <- getNeighboursMutable position mutableBoard
                                                                     fixBoardMutableHelper (neighbours ++ queue) (position:fixedPositions)
                                                     else fixBoardMutableHelper queue fixedPositions

anyM :: Monad m => (a -> m Bool) -> [a] -> m Bool
anyM _ [] = return False
anyM predicate (x:xs) = predicate x >>= (\found -> if found then return True else anyM predicate xs)

main :: IO ()
main = do
        board <- parseBoard <$> readFile "Day 9/9.txt"
        let fixedBoard = fixBoard board
            fixedBoardPrintTime = computePrintTime fixedBoard
            connectedBoard = connectBoard fixedBoard
            connectedBoardPrintTime = computePrintTime connectedBoard
        putStrLn $ show fixedBoardPrintTime
        putStrLn $ show connectedBoardPrintTime
        