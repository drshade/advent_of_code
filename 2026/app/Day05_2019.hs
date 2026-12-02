module Day05_2019 where

import           Control.Lens
import           Handy
import           Prelude              hiding (some)
import           Text.Megaparsec      hiding (State)
import           Text.Megaparsec.Char

input :: IO [Int]
input = parse' ((num <|> negativenum) `sepBy` char ',' <* newline <* eof) <$> puzzle Main 2019 5

step :: Int -> State [Int] ()
step pc = do
    prog <- get
    case drop pc prog of          -- Lens get by index: `^?! ix n`
        (1:op1:op2:op3:_) -> do   -- Lens set by index: `& ix n .~ v`
                put $ prog & ix op3 .~ (prog ^?! ix op1 + prog ^?! ix op2)
                step $ pc + 4
        (2:op1:op2:op3:_) -> do
                put $ prog & ix op3 .~ (prog ^?! ix op1 * prog ^?! ix op2)
                step $ pc + 4
        (3:op1) -> do
                -- somehow take input? and then store in address op1
                step $ pc + 2
        (4:op1) -> do
                -- output the value of whatever is in address op1
                step $ pc + 2
        (99:_) -> pure () -- prog ends!
        _ -> error "invalid opcode!"

part1, part2 :: IO Int
part1 = sum <$> input
part2 = sum <$> input
