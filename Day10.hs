import qualified Data.Map as M
import Data.List (groupBy)
import Algorithm.Search (bfs,dfs, dijkstra, aStar)
import Data.Maybe (fromJust)

type Pos = (Int,Int)
type Grid = M.Map Pos Char

asMap :: [String] -> Grid
asMap lines = M.fromList [((x,y), lines !! y !! x) | y <- [0..length lines-1], x <- [0..length (head lines)-1]]

neighbors :: Pos -> [Pos]
neighbors (x,y) = [(x,y-1),(x,y+1),(x-1,y),(x+1,y)]

successors :: Grid -> Pos -> [Pos]
successors grid = filter isSpace . neighbors
    where isSpace p = M.findWithDefault '#' p grid `elem` ".@S"

goal :: Grid -> Pos -> Bool
goal grid pos = M.findWithDefault '#' pos grid == 'S'

solve :: Grid -> Pos -> [Pos]
solve grid start = fromJust $ dfs (successors grid) (goal grid) start

starts :: Grid -> [Pos]
starts = M.keys . M.filter (=='@')

part1 :: [Grid] -> Int
part1 = product . map (sum . map length . solutions)
    where solutions grid = map (solve grid) (starts grid)

preCalcHeuristic :: Grid -> M.Map Pos Int
preCalcHeuristic grid = M.mapWithKey precompute $ M.filter (`elem` ".@S") grid
    where precompute pos _ = length $ fromJust $ dfs (successors grid) (goal grid) pos

broadcastSucc :: Grid -> [Pos] -> [[Pos]]
broadcastSucc grid positions = map (\ o -> map (check . move o) positions) offsets
    where offsets = [(0,-1),(0,1),(-1,0),(1,0)]
          move (ox,oy) (x,y) = ((x,y),(x+ox,y+oy))
          check (pos,newPos) = if M.findWithDefault '#' newPos grid `elem` "@.S" then newPos else pos

broadcastGoal :: Grid -> [Pos] -> Bool
broadcastGoal grid bots = all atGoal bots
    where atGoal pos = goal grid pos

broadcastSolve :: Grid -> [[Pos]]
broadcastSolve grid = snd $ fromJust $ aStar (broadcastSucc grid) (const $ const 1) heuristic (broadcastGoal grid) (starts grid)
    where precalc = preCalcHeuristic grid
          estimate pos = fromJust $ M.lookup pos precalc
          heuristic = maximum . map estimate

part2 :: [Grid] -> Int
part2 = product . map (length . broadcastSolve)

main = do
    grids <- map asMap . filter (/=[""]) . groupBy (\a b -> null a == null b) . lines <$> readFile "day10.txt"
    print $ part1 grids
    print $ part2 grids
