module Day01 where

import           Handy
import           Prelude              hiding (some)
import           Text.Megaparsec
import           Text.Megaparsec.Char

input :: IO [Int]
input = parse' (num `endBy` newline <* eof) <$> puzzle Main 2026 1

part1, part2 :: IO Int
part1 = product . fmap fst . take 3 . freqs <$> input
part2 = product . fmap fst . take 3 . reverse . freqs <$> input
