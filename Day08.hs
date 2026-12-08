import Data.List.HT (takeUntil)

step :: (Int,String) -> (Int,String)
step (n,password) = (n+1, password ++ reverse (take n $ drop (n-1) $ password))

part1 :: String -> Int -> Int -> String
part1 seed index len = take len $ drop (index-1) $ snd $ last $ takeUntil (\(n,pass) -> length pass >= index+len-1) $ iterate step (1,seed)

part2 :: String -> Integer -> Integer -> String
part2 seed index len = if index < 50000 then part1 seed (fromIntegral index) (fromIntegral len) else part2 seed index' len
    where reduce = a002024' index
          prefixLen = a002017 (reduce-1) + (fromIntegral $ length seed) + 1
          offset = index - prefixLen
          index' = (2 * reduce) - len - offset

a002024' :: Integer -> Integer
a002024' = round . sqrt . (* 2) . fromIntegral

a002017 :: Integer -> Integer
a002017 n = n * (n + 1) `div` 2

main = do
    [seed, index, len] <- map (last.words) . lines <$> readFile "day08.txt"
    -- print $ part1 "abcde" 60 8
    -- print $ part2 "abcde" (10^14+60) 8
    print $ part1 seed (read index) (read len)
    print $ part2 seed (10^14+read index) (read len)
