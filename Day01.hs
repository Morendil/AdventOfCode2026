import Data.List (sortOn, group, sort)
import Data.Ord (Down(..))

parse :: String -> Int
parse = read

frequency :: Ord a => (Int -> a) -> [Int] -> [Int]
frequency way = map head . sortOn (way . length) . group . sort

podium :: [Int] -> Int
podium = product . take 3

part1 :: [Int] -> Int
part1 = podium . frequency Down

part2 :: [Int] -> Int
part2 = podium . frequency id

main = do
    ids <- map parse . lines <$> readFile "day01.txt"
    print $ part1 ids
    print $ part2 ids