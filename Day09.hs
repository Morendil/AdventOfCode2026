import Test.Hspec
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Maybe (catMaybes, fromMaybe, isNothing, fromJust, isJust)
import Data.List ((\\), nub, intercalate)
import Algorithm.Search (dfs, bfs)
import Debug.Trace (traceWith,traceShow)

type Pos = (Int,Int)
type Dir = (Int,Int)
type Grid = M.Map Pos Char

asMap :: [String] -> Grid
asMap lines = M.fromList [((x,y), lines !! y !! x) | y <- [0..length lines-1], x <- [0..length (head lines)-1]]

display :: Grid -> [String]
display grid = [ [ M.findWithDefault '.' (x,y) grid | x <- [0..xMax]] | y <- [0..yMax]]
  where (xMax,yMax) = maximum $ M.keys grid

debugDisplay :: Grid -> String
debugDisplay grid = (intercalate "\n" $ display grid) ++ "\n\n"

flood :: Grid -> (S.Set Pos, S.Set Pos) -> (S.Set Pos, S.Set Pos)
flood grid (seen, edge) = (S.union seen edge, newEdge)
    where neighbours (x,y) = [(x-1,y),(x+1,y),(x,y-1),(x,y+1)]
          goVisit (x,y) = filter (\pos -> M.findWithDefault 'x' pos grid == '.') $ neighbours (x,y)
          maybeEdge = S.fromList $ concatMap goVisit edge
          newEdge = S.difference maybeEdge seen

converge :: Eq a => (a -> a) -> a -> a
converge = until =<< ((==) =<<)

constrain :: [Bool] -> Char -> Char
constrain [True,_,True,_] '.' = '|'
constrain [_,True,_,True] '.' = '-'
constrain [_,_,True,True] '.' = 'F'
constrain [True,True,_,_] '.' = 'J'
constrain [True,_,_,True] '.' = 'L'
constrain [_,True,True,_] '.' = '7'
constrain _ c = c

deduce :: Grid -> (Int,Int) -> Char -> Char
deduce grid (x,y) '#' = '#'
deduce grid (x,y) c = if twoFalse then constrain forceTrue c else if twoTrue then constrain forceFalse c else c
    where twoFalse = length (filter (not) $ catMaybes around) == 2
          forceTrue = map (fromMaybe True) around
          twoTrue = length (filter (id) $ catMaybes around) == 2
          forceFalse = map (fromMaybe False) around
          around = neighbors grid (x,y)

neighbors :: Grid -> (Int,Int) -> [Maybe Bool]
neighbors grid (x,y) = [toTop $ at (x,y-1),toLeft $ at (x-1,y),toBottom $ at (x,y+1),toRight $ at (x+1,y)]
    where at p = M.findWithDefault '#' p grid 
          toTop c = if c `elem` "#JL-" then Just False else if c `elem` "|F7" then Just True else Nothing
          toLeft c = if c `elem` "#|J7" then Just False else if c `elem` "-FL" then Just True else Nothing
          toRight c = if c `elem` "#|FL" then Just False else if c `elem` "-J7" then Just True else Nothing
          toBottom c = if c `elem` "#7F-" then Just False else if c `elem` "|JL" then Just True else Nothing

step :: Grid -> Grid
step grid = M.mapWithKey (deduce grid) grid

times :: M.Map Char Int
times = M.fromList [('|',2),('-',3),('F',5),('7',7),('L',11),('J',13)]

time :: Grid -> Int
time grid = sum $ M.elems $ M.mapWithKey score grid
    where score (x,y) c = (1000*x+(y+1)) * M.findWithDefault 0 c times

fillOut :: Grid -> Grid
fillOut = converge step

part1 :: Grid -> Int
part1 = time . fillOut

possibles :: [Maybe Bool] -> [Char]
possibles around = nub $ raw \\ ".'"
    where candidates = map split around
          twoEnds = filter (\s -> (length (filter (==Just True) s) == 2)) $ sequence candidates
          raw = map (flip constrain '.' . map (== Just True)) $ twoEnds
          split j@(Just _) = [j]
          split Nothing = [Nothing, Just True]

next :: Char -> (Pos,Dir) -> (Pos,Dir)
next '|' ((x,y),(0,-1)) = ((x,y-1),(0,-1))
next '|' ((x,y),(0, 1)) = ((x,y+1),(0, 1))
next '-' ((x,y),(-1,0)) = ((x-1,y),(-1,0))
next '-' ((x,y),( 1,0)) = ((x+1,y),( 1,0))
next 'F' ((x,y),(0,-1)) = ((x+1,y),( 1,0))
next 'F' ((x,y),(-1,0)) = ((x,y+1),(0, 1))
next 'J' ((x,y),(0, 1)) = ((x-1,y),(-1,0))
next 'J' ((x,y),( 1,0)) = ((x,y-1),(0,-1))
next '7' ((x,y),(0,-1)) = ((x-1,y),(-1,0))
next '7' ((x,y),( 1,0)) = ((x,y+1),(0, 1))
next 'L' ((x,y),(0, 1)) = ((x+1,y),( 1,0))
next 'L' ((x,y),(-1,0)) = ((x,y-1),(0,-1))
next c (p,d) = error $ "Trying to chase from "++show p++" toward "++show d++" with "++[c]

chase :: (S.Set Pos,Pos,Dir,Grid) -> (S.Set Pos,Pos,Dir,Grid)
chase (s,p,d,g) = if exit || loop then (s,p,d,g) else chase (S.insert p s,p',d',g)
    where current = fromJust $ M.lookup p g
          exit = current == '.'
          loop = p `elem` s
          (p',d') = next current (p,d)

successors :: (Pos,Dir,Grid) -> [(Pos,Dir,Grid)]
successors state@(p,d,g) = map succ (traceWith (show.length) candidates)
    where (_,p',d',g') = chase (S.empty,p,d,g)
          candidates = possibles $ neighbors g' p'
          succ c = (p',d',M.insert p' c g')

goal :: (Pos,Dir,Grid) -> Bool
-- need to check the single loop or not ?
goal (p,d,g) = remain == 0 -- '.' `notElem` (traceShow "goal?" g)
    where remain2 = length $ M.filter (=='.') g
          remain = if remain2 < 1525 then traceShow (debugDisplay g) remain2 else traceWith (\n->"?:"++show n) remain2

part2 :: Grid -> Int
part2 grid = time found
    where (p,d,found) = last $ fromJust $ dfs successors goal ((0,0),(0,-1),fillOut grid)

main = do
    board <- asMap . lines <$> readFile "day09.txt"
    -- putStrLn $ debugDisplay $ fillOut board
    -- print $ part1 board
    print $ part2 board
    -- mapM_ putStrLn $ display $ fillOut board

test :: IO ()
test = hspec $ do
  describe "Making deductions" $ do
    it "should fill out a tiny board correctly" $ do
        display (fillOut $ asMap ["..",".."]) `shouldBe` ["F7","LJ"]
    it "should fill out a medium board correctly" $ do
        display (fillOut $ asMap ["...#..","......","F...F.","L..7..","......","...#.."]) `shouldBe` ["F-7#F7","L.....","F..JF.","L..7..","F.....","L-J#LJ"]
  describe "Timing print times" $ do
    it "should give the expected outputs for a tiny board" $ do
        time (asMap ["F-7","|#|","L-J"]) `shouldBe` 50104
    it "should give the expected output for a medium filled out board" $ do
        time (asMap ["F-7#F7","L.....","F..JF.","L..7..","F.....","L-J#LJ"]) `shouldBe` 290521
  describe "Combining capabilities" $ do
    it "should give the expected output for a medium board starting with unknowns" $ do
        time (fillOut $ asMap ["...#..","......","F...F.","L..7..","......","...#.."]) `shouldBe` 290521
