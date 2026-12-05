import Data.List (nub)
import Data.List.Extra (replace)
import Numeric (showOct)
import Data.Char (digitToInt)

interpret :: Int -> String -> Int
interpret n button | '-' `elem` button = read (replace [button !! 1] [button !! 4] (show n))
interpret n button | 'o' `elem` button = read (showOct n "")
interpret n button | '*' `elem` button = n * digitToInt (button !! 2)
interpret n button | '/' `elem` button = n `div` digitToInt (button !! 2)
interpret n button | 'b' `elem` button = n `div` 10
interpret n button = n * 10 + digitToInt (button !! 1)

guard :: Int -> String -> Int
guard n button = if result > 9999 then n else result
    where result = interpret n button 

combos :: Int -> [String] -> [[String]]
combos n buttons = sequence $ replicate n buttons

makeNumber :: [String] -> Int
makeNumber = foldl interpret 0

part1 :: [String] -> Int
part1 = sum . nub . map makeNumber . combos 3

converge :: Eq a => (a -> a) -> a -> a
converge = until =<< ((==) =<<)

step :: [String] -> [Int] -> [Int]
step buttons front = nub $ concatMap (\b -> map (`guard` b) front) buttons

part2 :: [String] -> Int
part2 buttons = sum $ converge (step buttons) [0]

main = do
    buttons <- words <$> readFile "day05.txt"
    print $ part1 buttons
    print $ part2 buttons