import Data.List (elemIndex, sort, sortOn)
import Data.Maybe (fromJust)
import qualified Data.Map as M
import Test.Hspec

converge :: Eq a => (a -> a) -> a -> a
converge = until =<< ((==) =<<)

colors :: String
colors = cycle "roygbv"

step :: Int -> Char -> Int
step pos c = pos+1 + fromJust (elemIndex c $ drop ((pos+1) `mod` 6) colors)

part1 :: String -> Int
part1 = foldl step 0

bricks :: String -> M.Map Char Int
bricks = M.fromListWith (+) . map (,1)

best :: Int -> M.Map Char Int -> Char
best pos = last . sortOn (step pos) . M.keys

step2 :: (Int, M.Map Char Int) -> (Int, M.Map Char Int)
step2 (pos, bricks) | null bricks = (pos, bricks)
step2 (pos, bricks) = (pos', bricks')
    where which = best pos bricks
          n = M.findWithDefault 0 which bricks
          pos' = step pos which + 6 * (n-1)
          bricks' = M.delete which bricks

part2 :: String -> Int
part2 = fst . converge step2 . (0,) . bricks

main = do
    program <- readFile "day02.txt"
    print $ part1 program
    print $ part2 program

test :: IO ()
test = hspec $ do
  describe "Sample programs" $ do
    it "should give the expected outputs for part 1" $ do
        part1 "obbvb" `shouldBe` 16
        part1 "roygbv" `shouldBe` 11 
        part1 "vbgyor" `shouldBe` 30
        part1 "vvvvvv" `shouldBe` 35
    it "should give the expected outputs for part 2" $ do
        part2 "rybryb" `shouldBe` 32
        part2 "vrvbvg" `shouldBe` 33
        part2 "groovyyoyo" `shouldBe` 55
        part2 "roygbvroygbvroygbv" `shouldBe` 103
