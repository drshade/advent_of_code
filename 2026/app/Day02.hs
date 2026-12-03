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

-- First part 2 approach...
routemax :: String -> String
routemax route =
    unfoldr (\(p, remaining) ->
                if null remaining
                    then Nothing
                    else let best = maximumBy (comparing (dt p)) remaining
                          in Just (best, (best, delete best remaining))
            ) ('r', route)

-- Second part 2 approach (after a long cup of coffee...)
score' :: String -> Int
score' route =
    -- calculate how many of each colour we can loop through (r to r) as this is most expensive
    -- then add that to a loop through "rvbgyo" which is the most expensive route through all unique colours
    -- (assuming we have all the colours in our input - so filter if not)
    score (filter (`elem` route) "rvbgyo") + sum ((6*) . subtract 1 . snd <$> freqs route)

part1, part2 :: IO Int
part1 = score . ('r' :) <$> input
-- part2 = score . ('r' :) <$> routemax <$> input
part2 = score' . ('r' :) <$> input



