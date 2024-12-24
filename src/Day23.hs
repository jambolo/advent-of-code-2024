module Day23 (
    day23_part1,
    day23_part2
    ) where

import Data.List.Split (splitOn)
import qualified Data.Set as Set
import Debug.Trace ( trace, traceShow )

import Answer (Answer(..))

type Node = String
type Edge = (String, String)
type VisitedSet = Set.Set Node

cycleLength :: Int
cycleLength = 3

findAdjacents :: Node -> [Edge] -> [Node]
findAdjacents node edges =
    [if x == node then y else x | (x, y) <- edges, x == node || y == node]

findCyclesFrom :: Node -> [Node] -> [Edge] -> [[Node]]
findCyclesFrom start nodes edges =
    go 0 start Set.empty []
        where
            go :: Int -> Node -> VisitedSet -> [Node] -> [[Node]]
            go depth node visited path
                | node == start && depth == cycleLength = [path] -- Reached start on the last edge, add the path
                | node == start && depth > 0 = [] -- Reached start but not on the last edge, so ignore
                | depth == cycleLength = [] -- On the last edge, but it's not the start, so ignore
                | otherwise = -- Continue to the go nodes
                    let visited' = Set.insert node visited
                        path' = node : path
                        adjacents = filter (`elem` nodes) $ findAdjacents node edges
                        unvisited = filter (\a -> a == start || not (Set.member a visited')) adjacents
                    in
                        foldr (\n cycles -> go (depth + 1) n visited' path' ++ cycles) [] unvisited

findCycles :: [Node] -> [Edge] -> [[Node]]
findCycles [] _ = []
findCycles [_] _ = []
findCycles [_, _] _ = []
findCycles nodes@(node:nodes') edges =
    findCyclesFrom node nodes edges ++ findCycles nodes' edges

dedupCycles :: [[Node]] -> [[Node]]
dedupCycles cycles =
    map Set.toList $ Set.toList $ Set.fromList $ map Set.fromList cycles

-- Returns the number of cycles containing a node starting with 'T'
countCyclesWithANodeStartingWithT :: [[Node]] -> Int
countCyclesWithANodeStartingWithT cycles =
    length $ filter (any (\n -> case n of (c:_) -> c == 't'; [] -> False)) $ Set.toList cycles

-- Part 1

day23_part1 :: String -> IO Answer
day23_part1 input = do
    let edges = map (\e -> (
                case  splitOn "-" e of
                    [x, y] -> (x, y)
                    _ -> error "Invalid edge format"
                    )
                ) $ lines input
--    print (length edges, edges)
    let nodes = Set.toList $ Set.fromList $ concatMap (\(x, y) -> [x, y]) edges
--    print (length nodes, nodes)
    let cycles = dedupCycles $ findCycles nodes edges
--    print (length cycles, cycles)
    let result = countCyclesWithANodeStartingWithT cycles
    return (Ints [result])

edgeExists :: [Edge] -> Node -> Node -> Bool
edgeExists edges x y = (x, y) `elem` edges || (y, x) `elem` edges

findCompleteSubgraph :: [Node] -> [Edge] -> [Node]
findCompleteSubgraph nodes edges = go [head nodes] [] []
    where
        go :: [Node] -> [Node] -> [Node] -> [Node]
        go [] _ subgraph = subgraph
        go (node:queue) visited subgraph
            | node `elem` visited = trace (show node ++ " in visited " ++ show visited) go queue visited subgraph
            | not (all (edgeExists edges node) subgraph) = trace (show node ++ " not connected to subgraph" ++ show subgraph) go queue (node:visited) subgraph
            | otherwise =
                let unvisited = filter (`notElem` visited) $ findAdjacents node edges
                in trace ("adding " ++ show node ++ " to subgraph " ++ show subgraph ++ " and adding " ++ show unvisited ++ " to queue " ++ show queue) go (queue ++ unvisited) (node:visited) (node:subgraph)


findAllCompleteSubgraphs :: [Node] -> [Edge] -> [[Node]] -> [[Node]]
findAllCompleteSubgraphs nodes edges = go nodes 
    where
        go :: [Node] -> [[Node]] -> [[Node]]
        go [] _ = []
        go ns cycle =
            let subgraph = findCompleteSubgraph ns edges
            in trace ("Found " ++ show subgraph) subgraph : go (filter (`notElem` subgraph) ns)

-- Part 2
day23_part2 :: String -> IO Answer
day23_part2 input = do
    let edges = map (\e -> (
                case  splitOn "-" e of
                    [x, y] -> (x, y)
                    _ -> error "Invalid edge format"
                    )
                ) $ lines input
    print (length edges, edges)
    let nodes = Set.toList $ Set.fromList $ concatMap (\(x, y) -> [x, y]) edges
    print (length nodes, nodes)
    let cycles = dedupCycles $ findCycles nodes edges
    print cycles
    let completes = findAllCompleteSubgraphs cycles nodes edges
    print (length completes, completes)

    return (Ints [])
