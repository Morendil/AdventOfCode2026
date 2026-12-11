import Data.Maybe (isNothing, fromJust)
import Test.Hspec
import Data.List (sort)

data Operation = Shift Int | Flip Int
    deriving (Eq,Show)
data Condition = Over Int | Under Int
    deriving (Eq,Show)
data Rule = Alter Operation | Split Operation Condition
    deriving (Eq,Show)

parse :: String -> Rule
parse line = if length tokens > 5 then Split op cond else Alter op
    where tokens = words line
          pivot = read $ tokens !! 8
          op = if tokens !! 3 == "-" then Flip (read $ tokens !! 2) else Shift (read $ tokens !! 4)
          cond = if tokens !! 7 == ">" then Over pivot else Under pivot

execute :: Int -> Rule -> Int
execute acc (Alter (Flip n)) = n - acc
execute acc (Alter (Shift n)) = acc + n
execute acc (Split op (Over n)) = if acc > n then execute acc (Alter op) else acc
execute acc (Split op (Under n)) = if acc < n then execute acc (Alter op) else acc

part1 :: [Rule] -> Int
part1 = foldl execute 2026

invert :: Operation -> (Int,Int) -> (Int,Int)
invert (Flip n) (lower, upper) =  (n-upper,n-lower)
invert (Shift n) (lower, upper) = (lower-n,upper-n)

preimage :: Rule -> (Int,Int) -> [(Int,Int)]
preimage (Alter op) range = [invert op range]
preimage (Split op cond) range = (cut cond $ invert op range) ++ cut (flipCond cond) range
    where flipCond (Over n) = Under (n+1)
          flipCond (Under n) = Over (n-1)
          cut (Over n) (lower,upper) = if upper <= n then [] else [(max lower (n+1),upper)]
          cut (Under n) (lower,upper) = if lower >= n then [] else [(lower,min upper (n-1))]

coalesce :: [(Int,Int)] -> [(Int,Int)]
coalesce [] = []
coalesce [x] = [x]
coalesce ((l1,u1):(l2,u2):rest) | l2 == u1+1 = coalesce $ (l1,u2):rest
coalesce ((l1,u1):(l2,u2):rest) | (l2 >= l1 && l2 <= u1) = coalesce $ (l1,max u1 u2):rest
coalesce (x1:x2:rest) = x1 : coalesce (x2:rest)

part2 :: [Rule] -> Int
part2 program = sum $ map count $ foldr pre [(2026,2026)] program
    where pre rule rs = coalesce $ sort $ concatMap (preimage rule) rs
          count (l,u) = u-l+1

main = do
    program <- map parse . lines <$> readFile "day11.txt"
    print $ part1 program
    print $ part2 program
