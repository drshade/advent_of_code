module Day02 where

import           Handy
import           Prelude              hiding (some)
import           Text.Megaparsec
import           Text.Megaparsec.Char

input :: IO String
input = parse' (some letterChar <* newline <* eof) <$> puzzle Main 2026 2

dt :: Char -> Char -> Int
dt a b = let pad = "roygbv"
             p1 = fromMaybe (error "bad char") $ elemIndex a pad
             p2 = fromMaybe (error "bad char") $ elemIndex b pad
          in if p2 - p1 <= 0 then p2 - p1 + length pad else p2 - p1

score :: String -> Int
score i = sum $ zipWith dt i (drop 1 i)

routemax :: String -> String
routemax i = unfoldr (\(p, remaining) ->
                if null remaining
                    then Nothing
                    else let best = maximumBy (comparing (dt p)) remaining
                          in Just (best, (best, delete best remaining))
             ) ('r', i)

part1, part2 :: IO Int
part1 = score . ('r' :) <$> input
part2 = score . ('r' :) <$> routemax <$> input



