import Text.ParserCombinators.ReadP
import Data.Char (isNumber, isAsciiUpper)
import qualified Control.Monad.State as S
import qualified Data.Map as M
import Data.Maybe (fromJust, isJust)

type Resolved = M.Map String Pos
type Instructions = M.Map String Instruction

type Pos = (Int,Int)
type Waypoints = (String, String)
type Offset = (Pos, String)

data Instruction = Exact Pos | Between Waypoints | From Offset
    deriving (Eq, Show)

location :: ReadP (String, Instruction)
location = (,) <$> ident <*> choice [Exact <$> exact, Between <$> between, From <$> from]
    where exact = string " is at " *> pos
          between = (,) <$> (string " is between " *> ident) <*> (string " and " *> ident)
          from = (,) <$> (string " is " *> pos) <*> (string " from " *> ident)

ident :: ReadP String
ident = many1 (satisfy isAsciiUpper)

pos :: ReadP Pos
pos = (,) <$> number <*> (string "," *> number)

number :: ReadP Int
number = (*) <$> option 1 sign <*> (read <$> many1 (satisfy isNumber))
    where sign = choice [minus, plus]
          minus = const (-1) <$> char '-'
          plus = const 1 <$> char '+'

add :: Pos -> Pos -> Pos
add (x1,y1) (x2,y2) = (x1+x2,y1+y2)

avg :: Pos -> Pos -> Pos
avg (x1,y1) (x2,y2) = ((x1+x2)`div`2,(y1+y2)`div`2)

resolve :: Instructions -> (Resolved, String) -> (Resolved, Pos)
resolve guide (resolved, which) =
    let found = M.lookup which resolved
        hint = M.lookup which guide
        howto = if isJust hint then fromJust hint else error which
    in
    if isJust found then (resolved, fromJust found) else
        case howto of
            Exact pos -> (resolved,pos)
            From (offset,target) -> (r1,add offset p1)
                where (r1,p1) = resolve guide (resolved,target)
            Between (t1,t2) -> (r2, avg p1 p2)
                where (r1,p1) = resolve guide (resolved,t1)
                      (r2,p2) = resolve guide (r1,t2)

part1 :: Instructions -> Pos
part1 guide = snd $ resolve guide (M.empty,"SHOVEL")

part2 :: Instructions -> Pos
part2 guide = snd $ resolve guide (M.empty,"X")

main = do
    instructions <- M.fromList . fromJust . parseMaybe (sepBy1 location (string "\n")) <$> readFile "day07.txt"
    print $ part1 instructions

parseMaybe :: ReadP a -> String -> Maybe a
parseMaybe parser input =
    case reverse $ readP_to_S parser input of
        [] -> Nothing
        ((result, _):_) -> Just result
