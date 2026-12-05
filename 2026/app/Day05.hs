module Day05 where

import           Control.Monad.State
import           Data.List.Extra      (replace)
import           Data.Set             hiding (filter, foldr)
import           Handy
import           Prelude              hiding (Op, State, empty, execState,
                                       fromList, null, singleton, some, toList,
                                       try, union)
import           Text.Megaparsec      hiding (State, empty)
import           Text.Megaparsec.Char

data Op = Plain Int | Multiply Int | Divide Int | Replace Int Int | Oct | Bksp

input :: IO [Op]
input = parse' ((op `sepBy` hspace1) <* newline <* eof) <$> puzzle Main 2026 05
    where op = choice $ try <$>
                [ Plain <$> instr num
                , Multiply <$> instr (char '*' *> num)
                , Divide <$> instr (char '/' *> num)
                , instr $ Replace <$> num <* string "->" <*> num
                , Oct <$ instr (string "oct")
                , Bksp <$ instr (string "bksp")
                ]
          instr = between (char '[') (char ']')

proc :: Op -> Int -> Int
proc = \case
    Plain v         -> \s -> if s == 0 then v else (s * 10) + v
    Multiply v      -> (* v)
    Divide v        -> (`div` v)
    Replace src tgt -> \s -> read $ replace (show src) (show tgt) (show s)
    Oct             -> \s -> read $ showOct s ""
    Bksp            -> \s -> if s < 10 then 0 else read (init (show s))

run :: Int -> [Op] -> Int
run initial ops = foldr proc initial (reverse ops)

pressevery :: [Op] -> Set Int -> Set Int -> Set Int
pressevery ops seen frontier =
    if null frontier then seen
    else
        let displays :: Set Int
            displays = fromList -- run every op for every frontier, throwing away invalids
                        $ filter (<= 9999)
                        $ [ proc op display | display <- toList frontier, op <- ops ]
            -- every display adds to the frontier, unless we've seen it already
            frontier' = difference (union frontier displays) seen
            seen' = union seen displays
         in pressevery ops seen' frontier'

part1, part2 :: IO Int
part1 = do
    ops <- input
    pure $ sum $ nub $ run 0 <$> ([1..3] >>= combinations ops)
part2 = do
    ops <- input
    pure $ sum $ pressevery ops empty (singleton 0)
