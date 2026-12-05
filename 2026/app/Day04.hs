module Day04 where

import           Data.List.Split      (chunksOf)
import           Handy                hiding (combinations)
import           Prelude              hiding (some)
import           Text.Megaparsec
import           Text.Megaparsec.Char

input :: IO [String]
input = parse' (some (p <* newline) <* eof) <$> puzzle Main 2026 4
    where p = some (char '?' <|> letterChar)

-- all combinations of the input chars
combinations :: Int -> [String]
combinations len = cycle <$> replicateM len "roygbv"

-- does "ro?g" match "?oy?"? either side can include '?'
matches :: String -> String -> Bool
matches (i:is) (m:ms)
    | i == '?' || m == '?' = matches is ms
    | m == i               = matches is ms
    | otherwise            = False
matches _ _                = True -- either side runs out

-- bruteforce through all lengths looking for matching combination
minprint :: String -> Int
minprint input' =
    fromMaybe (error "errrrr")
        $ find (any (matches input') . combinations) [1..]

part1, part2 :: IO Int
part1 = sum . fmap minprint <$> input -- slow but who cares
part2 = do
    i <- join <$> input -- combine all the things
    -- break the input into chunks of all lengths
    let chunks = (`chunksOf` i) <$> [1..]
    -- looking for where all chunks match each other
    let allmatch = all (uncurry matches) . pairup
    -- find first chunks which passes, and return its length
    pure $ maybe (error "ooops") (length . (!! 0)) $ find allmatch chunks
