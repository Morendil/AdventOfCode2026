import Data.Char (isDigit)
import qualified Data.Map as M
import qualified Data.Set as S
import Algorithm.Search
import Data.Maybe (fromJust)
import Data.List ((\\))
import Data.Tuple (swap)

type Wires = M.Map Int (S.Set Int)
type Grid = M.Map (Int,Int) Int
type InvGrid = M.Map Int (Int,Int)

parse :: String -> (Int, S.Set Int)
parse = assoc . map read . words . map clean
    where assoc xs = (head xs, S.fromList $ tail xs)
          clean c | isDigit c = c
          clean c = ' '

oneWay :: [String] -> Wires
oneWay = M.fromListWith S.union . map parse

invert :: Wires -> Wires
invert = M.fromListWith S.union . concatMap splat . M.toList
    where splat :: (Int, S.Set Int) -> [(Int,S.Set Int)]
          splat (from, to) = map (,S.fromList [from]) (S.toList to)

toWires :: [String] -> Wires
toWires instructions = M.unionWith S.union one (invert one)
    where one = oneWay instructions

findEdge :: Wires -> [Int]
findEdge wires = start : (snd $ fromJust $ dijkstra succ (const $ const 1) goal start)
    where at n = M.findWithDefault S.empty n wires
          succ n = at n
          goal m = m /= start && length (at m) == 2
          start = head $ M.keys $ M.filter ((==)2.length) $ wires

unfurl :: Wires -> Grid -> [Int] -> Int -> Grid
unfurl wires grid [] row = grid
unfurl wires grid edge row = unfurl wires thisGrid nextEdge (row+1)
    where nextEdge = concatMap (\n -> take 1 $ filter (not . (`elem` thisGrid)) (S.toList $ at n)) edge
          thisEdge = zip (zip [0..] (repeat row)) edge
          thisGrid = M.union grid $ M.fromList thisEdge
          at n = M.findWithDefault S.empty n wires

unfold :: Wires -> Grid
unfold wires = unfurl wires M.empty (findEdge wires) 0

part1 :: [String] -> Int
part1 instructions = fromJust $ M.lookup (w`div`2,h`div`2) grid
    where wires = toWires instructions
          grid = unfold wires
          (w,h) = maximum $ M.keys grid

inverted :: Grid -> InvGrid
inverted = M.fromList . map swap . M.toList

flipX :: InvGrid -> InvGrid
flipX grid = M.fromList $ map flipOne $ M.toList grid
    where (w,h) = maximum $ M.elems grid
          flipOne (n,(x,y)) = (n,(w-x,y))

flipY :: InvGrid -> InvGrid
flipY grid = M.fromList $ map flipOne $ M.toList grid
    where (w,h) = maximum $ M.elems grid
          flipOne (n,(x,y)) = (n,(x,h-y))

swapXY :: InvGrid -> InvGrid
swapXY grid = M.fromList $ map swapOne $ M.toList grid
    where swapOne (n,(x,y)) = (n,(y,x))

offset :: (Int, Int) -> InvGrid -> InvGrid
offset (ox,oy) grid = M.fromList $ map offsetOne $ M.toList grid
    where offsetOne (n,(x,y)) = (n,(x+ox,y+oy))

maybeSwapXY :: InvGrid -> InvGrid -> InvGrid
maybeSwapXY target grid = if (abs (x2-x1) == abs (rx2-rx1)) then grid else swapped
    where swapped = swapXY grid
          (rx1,ry1) = fromJust $ M.lookup 1 target
          (rx2,ry2) = fromJust $ M.lookup 2 target
          (x1,y1) = fromJust $ M.lookup 1 grid
          (x2,y2) = fromJust $ M.lookup 2 grid

maybeFlipX :: InvGrid -> InvGrid -> InvGrid
maybeFlipX target grid = if (signum (x2-x1) == signum (rx2-rx1)) then grid else flipX grid
    where (rx1,ry1) = fromJust $ M.lookup 1 target
          (rx2,ry2) = fromJust $ M.lookup 2 target
          (x1,y1) = fromJust $ M.lookup 1 grid
          (x2,y2) = fromJust $ M.lookup 2 grid

maybeFlipY :: InvGrid -> InvGrid -> InvGrid
maybeFlipY target grid = if (signum (y2-y1) == signum (ry2-ry1)) then grid else flipY grid
    where (rx1,ry1) = fromJust $ M.lookup 1 target
          (rx2,ry2) = fromJust $ M.lookup 2 target
          (x1,y1) = fromJust $ M.lookup 1 grid
          (x2,y2) = fromJust $ M.lookup 2 grid

maybeOffset :: InvGrid -> InvGrid -> InvGrid
maybeOffset target grid = offset (rx1-x1,ry1-y1) grid
    where (rx1,ry1) = fromJust $ M.lookup 1 target
          (x1,y1) = fromJust $ M.lookup 1 grid

part2 :: [String] -> (Int,Int)
part2 instructions = do
    let wires = toWires instructions
        target = M.fromList $ [(1,(47,30)),(2,(29,59)),(3,(56,35))]
        wanted = 2026
        -- for the sample use
        -- target = M.fromList $ [(1,(11,20)),(2,(10,22)),(3,(12,20))]
        -- wanted = 7
        oriented = maybeOffset target $ maybeFlipY target $ maybeFlipX target $ maybeSwapXY target $ inverted $ unfold wires
    fromJust $ M.lookup wanted oriented

main = do
    instructions <- lines <$> readFile "day06.txt"
    print $ part1 instructions
    print $ part2 instructions