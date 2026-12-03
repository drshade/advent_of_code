module Day03 where

import           Data.Set             hiding (filter)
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

-- Check all four corners are members of the grid for each possible rotation
rotsquare :: Set XY -> XY -> XY -> Int
rotsquare grid (ax,ay) (bx,by) =
    let rotated step = [(ax+step,ay), (bx,ay+step), (bx-step,by), (ax,by-step)]
     in length $ filter (\step -> all (`member` grid) $ rotated step) [0..(bx-ax)-1]

part1, part2 :: IO Int
part1 = do
    grid <- input
    let (maxx, maxy) = (maximum *** maximum) . unzip . toList $ grid
    let expand (x,y) = [(x+a,y+a) | a <- [1..min (maxx-x) (maxy-y)]]
    pure $ length $ concatMap (\p -> filter (square grid p) $ expand p) (toList grid)

part2 = do
    grid <- input
    let (maxx, maxy) = (maximum *** maximum) . unzip . toList $ grid
    let expand (x,y) = [(x+a,y+a) | a <- [1..min (maxx-x) (maxy-y)]]
    pure $ sum $ concatMap (\p -> rotsquare grid p <$> expand p) [(x,y) | x <- [0..maxx], y <- [0..maxy]]
