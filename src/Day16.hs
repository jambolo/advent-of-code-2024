module Day16 (
    day16_part1,
    day16_part2
    ) where

import qualified Data.Array as Array
import qualified Data.HashSet as HashSet
import qualified Data.HashMap.Strict as HashMap
import Data.Graph.AStar ( aStar )
--import Data.Maybe (fromMaybe)
--import Data.List (sort)

import Answer (Answer(..))

type Point3 = (Int, Int, Int)
type Point2 = (Int, Int)
type PointSet2 = HashSet.HashSet Point2
type PointSet3 = HashSet.HashSet Point3
type Array2OfChar = Array.Array Point2 Char
type Neighborhood = Array.Array Point3 PointSet3
type Visited = HashMap.HashMap Point3 Int
type Path = [Point3]

createMap :: String -> Array2OfChar
createMap input =
    let a = lines input
        bottom = length a - 1
        right = case a of
            (row:_) -> length row - 1
            []      -> error "Input has no rows"
        bounds = ((0, 0), (bottom, right))
        elements = [((i, j), a !! i !! j) | i <- [0 .. bottom], j <- [0 .. right]]
    in Array.array bounds elements

-- Creates a HashSet of points without the direction
flattenPointSet :: PointSet3 -> PointSet2
flattenPointSet = HashSet.map (\(i, j, _) -> (i, j))

{-
-- Annotates the area with the given set of points
annotateMap :: Array2OfChar -> Char -> PointSet2 -> Array2OfChar
annotateMap area c points =
    let bounds = Array.bounds area
        elements = [(p, if HashSet.member p points then c else area Array.! p) | p <- Array.range bounds]
    in Array.array bounds elements

-- Prints the map to the console
printMap :: Array2OfChar -> IO ()
printMap area = do
    let ((top, left), (bottom, right)) = Array.bounds area
    mapM_ (\i -> do
        mapM_ (\j -> putChar (area Array.! (i, j))) [left .. right]
        putStrLn "") [top .. bottom]
-}

-- Neighbors function: adjacent cells in a grid
neighborsOf :: Neighborhood -> Point3 -> PointSet3
neighborsOf neighborhood p = neighborhood Array.! p

-- Turn cost function: cost of turning from direction d1 to direction d2
--    | 0 | 1 | 2 | 3
--  --+---+---+---+--
--  0 | 0 | 1 | 2 | 1
--  1 | 1 | 0 | 1 | 2
--  2 | 2 | 1 | 0 | 1
--  3 | 1 | 2 | 1 | 0
turnCost :: Int -> Int -> Int
turnCost d1 d2 = abs (((d1 - d2 + 2) `mod` 4) - 2) * 1000

-- Cost function: all moves have a cost of 1 plus the cost of turning (maybe twice)
moveCost :: Point3 -> Point3 -> Int
moveCost p1 p2 =
    let (i1, j1, d1) = p1
        (i2, j2, d2) = p2
        md = case (i2 - i1, j2 - j1) of
            (0, 1) -> 0
            (1, 0) -> 1
            (0, -1) -> 2
            (-1, 0) -> 3
            _ -> error "Invalid move!"
    in 1 + turnCost d1 md + turnCost md d2

-- Path cost function: cost of a path
pathCost :: Path -> Int
pathCost path = foldl (\acc (p1, p2) -> acc + moveCost p1 p2) 0 (zip path (drop 1 path))

-- Heuristic function: Manhattan distance to the goal
heuristic :: Point3 -> Point3 -> Int
heuristic (i1, j1, _) (i2, j2, _) =
    abs (i1 - i2) + abs (j1 - j2)

-- Goal predicate: have we reached the goal?
goal :: Point3 -> Point3 -> Bool
goal goalNode p =
    let (g_i, g_j, _) = goalNode
        (p_i, p_j, _) = p
    in g_i == p_i && g_j == p_j
{-
-- Valid cell predicate: is the cell a valid one?
validCell :: Array2OfChar -> Point2 -> Bool
validCell area p =
    Array.inRange (Array.bounds area) p && area Array.! p /= '#'
-}
-- Adds neighbors of the given point to the neighborhood
addNeighbors :: Point3 -> Neighborhood -> Neighborhood
addNeighbors (i, j, d) neighborhood =
    let adjacent = [(i, j + 1), (i - 1, j), (i, j - 1), (i + 1, j)]
        neighbors = [(i', j', d') | (i', j') <- adjacent, d' <- [0..3], abs d - d' /= 2]
    in neighborhood Array.// [((i, j, d), HashSet.fromList neighbors)]

-- Builds the list of valid neighbors for each point in the grid
buildNeighborhood :: Array2OfChar -> Neighborhood
buildNeighborhood area =
    let ((_, _), (bottom, right)) = Array.bounds area
        bounds = ((0, 0, 0), (bottom, right, 3))
        elements = [((i, j, d), HashSet.empty) | i <- [0 .. bottom], j <- [0 .. right], d <- [0..3]]
        neighborhood = Array.array bounds elements
        allAccessible = [(i, j, d) | i <- [0 .. bottom], j <- [0 .. right], area Array.! (i, j) /= '#', d <- [0..3]]
    in foldr addNeighbors neighborhood allAccessible

-- Part 1
day16_part1 :: String -> IO Answer
day16_part1 input = do
    let area = createMap input
--    print $ Array.bounds area
    let ((top, left), (bottom, right)) = Array.bounds area
    let start = (bottom - 1, left + 1, 0 :: Int)
    let end = (top + 1, right - 1, 0 :: Int)
--    print (start, end)
    let neighborhood = buildNeighborhood area
--    print neighborhood
    let path = aStar (neighborsOf neighborhood) moveCost (heuristic end) (goal end) start
    case path of
        Just p  -> do
--            putStrLn $ "Path found: " ++ show p
--            let area' = annotateMap area 'O' $ flattenPointSet $ HashSet.fromList p
--            printMap area'
            case p of
                (_:_) ->
                    let bestCost = pathCost (start:p)
                    in return (Ints [bestCost])
                [] -> error "No path found!"
        Nothing -> error "No path found!"

-- Updates the Visited map if the point is not in the map or if the given cost is less than the mapped cost
updateVisited :: Point3 -> Int -> Visited -> (Bool, Visited)
updateVisited p cost visited = case HashMap.lookup p visited of
    Nothing -> (True, HashMap.insert p cost visited)
    Just c -> if cost < c then (True, HashMap.insert p cost visited) else (cost == c, visited)

-- Naive breadth-first search to find all paths with the same cost as the best path
findAllPaths :: Neighborhood -> Point3 -> Point3 -> Int -> [Path]
findAllPaths neighborhood start end bestCost = go [[start]] (HashMap.fromList [(start, 0)])
  where
    go :: [Path] -> Visited -> [Path]
    go [] _ = []
    go ([]:frontier) visited = go frontier visited
    go (path@(p:_):frontier) visited
        | goal end p && currentCost == bestCost = path : go frontier visited -- save this path
        | currentCost > bestCost = go frontier visited -- Skip this path
        | goal end p = error "Goal reached before best cost!"
        | otherwise = -- fork the path in all directions
            let neighbors = neighborsOf neighborhood p
                (newFrontier, visited') = foldr (\p' (f, v) ->
                    let (updated, v') = updateVisited p' currentCost v
                        path' = p':path
                    in if updated then (path':f, v') else (f, v)
                    ) ([], visited) (HashSet.toList neighbors)
            in go (frontier ++ newFrontier) visited'
        where
            currentCost = pathCost (reverse path)

-- Part 2
day16_part2 :: String -> IO Answer
day16_part2 input = do
    let area = createMap input
--    print $ Array.bounds area
    let ((top, left), (bottom, right)) = Array.bounds area
    let start = (bottom - 1, left + 1, 0 :: Int)
    let end = (top + 1, right - 1, 0 :: Int)
--    print (start, end)
    let neighborhood = buildNeighborhood area
--    print neighborhood

    -- First, find the best path
    let path = aStar (neighborsOf neighborhood) moveCost (heuristic end) (goal end) start
    let bestCost = case path of
            Just p -> pathCost (start:p)
            Nothing -> error "No path found!"
--    putStrLn $ "Path found: " ++ show bestCost
--    let bestPath = annotateMap area 'O' $ flattenPointSet $ HashSet.fromList $ fromMaybe [] path
--    printMap bestPath

    -- Next, find all paths with the same cost as path using BFS
    let paths = findAllPaths neighborhood start end bestCost
--    print paths
    let spots = HashSet.fromList $ concat paths
--    print spots
--    print $ sort (HashSet.toList spots)
    let flattened = flattenPointSet spots
--    print $ sort (HashSet.toList flattened)
--    print flattened
--    let area' = annotateMap area 'O' flattened
--    printMap area'
    let result = HashSet.size flattened
    return (Ints [result])



