module Day03 where

import           Data.Set             hiding (drop, filter)
import           Handy
import           Prelude              hiding (fromList, some, toList)
import           Text.Megaparsec
import           Text.Megaparsec.Char

input :: IO (Set XY)
input = parse' (fromList <$> catMaybes <$> join <$> some p `endBy` newline <* eof) <$> puzzle Main 2026 3
    where p = (Just <$> sourcexy <* char '#') <|> (Nothing <$ char '.')

-- Just check all four corners are members of the grid
square :: Set XY -> XY -> XY -> Bool
square grid (ax,ay) (bx, by) = and [(x,y) `member` grid | x <- [ax,bx], y <- [ay,by]]

part1, part2 :: IO Int
part1 = do
    grid <- input
    let (maxx, maxy) = (maximum *** maximum) . unzip . toList $ grid
    let expand (x,y) = [(x+a,y+a) | a <- [1..min (maxx-x) (maxy-y)]]
    pure $ length $ concatMap (\p -> filter (square grid p) $ expand p) (toList grid)
part2 = do
    grid <- input
    -- pair up two points - only look for lines which are right and below
    let pairs = filter (\((ax,ay),(bx,by)) -> ax <= bx && ay < by) . pairup $ toList grid
    -- find their opposite counterparts - completing the square, then just look for those in the grid
    let opposites ((ax,ay), (bx,by)) = [(bx-dy, by+dx), (ax-dy, ay+dx)] where (dx,dy) = (bx-ax, by-ay)
    pure $ length $ filter (all (`member` grid) . opposites) pairs
