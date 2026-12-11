import Text.ParserCombinators.ReadP
import Data.Char (isNumber, isAsciiUpper)
import qualified Control.Monad.State as S
import qualified Data.Map as M
import Data.Maybe (fromJust, isJust)
import Data.Bifunctor (Bifunctor(second))
import Data.List ((\\))

type Pos = (Int,Int)
type Equation = ([(String,Int)],Pos)

-- Parsing

exact :: String -> Pos -> Equation
exact var pos = ([(var,1)],pos)

from :: String -> Pos -> String -> Equation
from var pos other = ([(var,1),(other,-1)],pos)

midpoint :: String -> String -> String -> Equation
midpoint a b c = ([(a,2),(b,-1),(c,-1)],(0,0))

location :: ReadP Equation
location = do
    choice [isAt, isFrom, isBetween]
    where isAt = exact <$> ident <*> (string " is at " *> pos)
          isFrom = from <$> ident <*> (string " is " *> pos) <*> (string " from " *> ident)
          isBetween = midpoint <$> ident <*> (string " is between " *> ident) <*> (string " and " *> ident)

ident :: ReadP String
ident = many1 (satisfy isAsciiUpper)

pos :: ReadP Pos
pos = (,) <$> number <*> (string "," *> number)

number :: ReadP Int
number = (*) <$> option 1 sign <*> (read <$> many1 (satisfy isNumber))
    where sign = choice [minus, plus]
          minus = const (-1) <$> char '-'
          plus = const 1 <$> char '+'

-- Solving

converge :: Eq a => (a -> a) -> a -> a
converge = until =<< ((==) =<<)

add :: Pos -> Pos -> Pos
add (x1,y1) (x2,y2) = (x1+x2,y1+y2)

mul :: Pos -> Int -> Pos
mul (x1,y1) s = (x1*s,y1*s)

addEq :: Equation -> Equation -> Equation
addEq (coeffs1,k1) (coeffs2,k2) = (combine coeffs1 coeffs2, add k1 k2)
    where combine c1 c2 = M.toList $ M.filter ((/=)0) $ M.fromListWith (+) (c1 ++ c2)

mulEq :: Equation -> Int -> Equation
mulEq (coeffs,k) s = (map (second (*s)) coeffs, k `mul` s)

about :: String -> [Equation] -> [Equation]
about var = filter ((var `elem`).map fst.fst)

pruneBut :: String -> [Equation] -> [Equation]
pruneBut root eqs = filter solvable eqs
    where solvable eq@(coeffs,_) = isExact eq || aboutRoot eq || noSingletons eq
          isExact (coeffs,_) = length coeffs == 1
          aboutRoot (coeffs,_) = any (==root) $ map fst coeffs
          noSingletons (coeffs,_) = all (\var -> length (about var eqs) > 1) (map fst coeffs)

coeff :: Equation -> String -> Int
coeff (coeffs,_) var = fromJust $ lookup var coeffs

eliminate :: [Equation] -> ([String], Equation) -> String -> ([String], Equation)
eliminate eqs state@(eliminated, eq) var = if null candidates then state else (gone++eliminated,result)
    where candidates = filter (not.any (`elem`eliminated).map fst.fst) $ about var eqs
          other = if length candidates > 1 then error $ "No equation or too many for "++var++" , "++show candidates++" for "++show state else head candidates
          lcoeff = coeff eq var
          rcoeff = coeff other var
          by = lcm lcoeff rcoeff
          left = if (lcoeff`div`by) == 1 then eq else mulEq eq (by`div`lcoeff)
          right = mulEq other (-1 * (by`div`rcoeff))
          -- might eliminate more than one
          gone = map fst coeffs \\ map fst coeffs'
          (coeffs,_)=eq
          result@(coeffs',_) = addEq left right

solveStep :: [Equation] -> ([String], Equation) -> ([String], Equation)
solveStep eqs state@(eliminated, eq) = foldl (eliminate eqs) state (vars eq \\ eliminated)
    where vars = map fst.fst

solveFor :: String -> [Equation] -> (Int,Int)
solveFor var eqs = reduce solved
    where pruned = pruneBut var eqs
          step = solveStep pruned
          start = ([var],head $ about var eqs)
          solved = snd $ converge step start
          reduce (coeffs,(kx,ky)) = (kx `div` xcoeff, ky `div` xcoeff)
            where xcoeff = snd $ head coeffs

part1 :: [Equation] -> (Int,Int)
part1 = solveFor "SHOVEL"

part2 :: [Equation] -> (Int,Int)
part2 = solveFor "X"

main = do
    equations <- fromJust . parseMaybe (sepBy1 location (string "\n")) <$> readFile "day07.txt"
    print $ part1 equations
    print $ part2 equations

parseMaybe :: ReadP a -> String -> Maybe a
parseMaybe parser input =
    case reverse $ readP_to_S parser input of
        [] -> Nothing
        ((result, _):_) -> Just result
