import Test.Hspec
import Data.List (elemIndices, tails)
import qualified Data.Map as M

type Pos = (Int,Int)
type Grid = M.Map Pos Char

allPairsWith :: (a -> a -> b) -> [a] -> [b]
allPairsWith fn l = [fn x y | (x:ys) <- tails l, y <- ys]

squares :: [String] -> Int
squares forest = length (filter id candidates)
    where grid = M.filter (=='#') $ asMap forest
          candidates = allPairsWith (findSquare grid False) (M.keys grid)

part1 :: [String] -> Int
part1 = squares

asMap :: [String] -> Grid
asMap lines = M.fromList [((x,y), lines !! y !! x) | y <- [0..length lines-1], x <- [0..length (head lines)-1]]

findSquare :: Grid -> Bool -> Pos -> Pos -> Bool
findSquare grid rotated p1 p2 = (x2 > x1 && y2 >= y1) && (rotated || y1 == y2) && M.member bl grid && M.member br grid
    where bl = (x1-(y2-y1),y1+(x2-x1))
          br = (x2-(y2-y1),y2+(x2-x1))
          ((x1,y1),(x2,y2)) = (p1, p2)

rotatedSquares :: [String] -> Int
rotatedSquares trees = length (filter id candidates)
    where grid = M.filter (=='#') $ asMap trees
          candidates = allPairsWith (findSquare grid True) (M.keys grid)

part2 :: [String] -> Int
part2 = rotatedSquares

main = do
    grid <- lines <$> readFile "day03.txt"
    print $ part1 grid
    print $ part2 grid

test :: IO ()
test = hspec $ do
  describe "Sample forests" $ do
    it "should give the expected outputs for part 1" $ do
        squares ["#...#",".....",".....",".....","#...#"] `shouldBe` 1
        squares ["#.###",".##.#","##.##",".#.#.",".##.#"] `shouldBe` 1
        squares ["#..#",".##.",".##.","#..#"] `shouldBe` 2
        squares ["#.#.#",".....","#.#.#",".....","#.#.#"] `shouldBe` 5
        squares ["#####","#####","#####","#####","#####"] `shouldBe` 30
    it "should give the expected outputs for part 2" $ do
        rotatedSquares ["#...#",".....",".....",".....","#...#"] `shouldBe` 1
        rotatedSquares [".#...","....#",".....","#....","...#."] `shouldBe` 1
        rotatedSquares ["..#....","....#..",".#....#","...#...","#....#.","..#....","....#.."] `shouldBe` 6
        rotatedSquares ["#.###",".##.#","##.##",".#.#.",".##.#"] `shouldBe` 5
        rotatedSquares ["#######","#######","#######","#######","#######","#######","#######"] `shouldBe` 196
