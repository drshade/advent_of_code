module Day06 where

import qualified Data.Map             as Map
import           Handy
import           Prelude              hiding (some)
import           Text.Megaparsec
import           Text.Megaparsec.Char

input :: IO [(Int,Int)]
input = parse' (join <$> p `endBy` newline <* eof) <$> puzzle Main 2026 06
    where
        p :: Parser' [(Int,Int)]
        p = do
            from <- num <* char '-'
            to   <- num `sepBy` (char ',')
            pure $ (from,) <$> to

-- return every combination of values fitting into slots
fit :: [value] -> [slot] -> [[(slot, value)]]
fit [] _ = [[]] -- run out of values, so thats an complete universe
fit vals slots =
    if length slots < length vals then [] -- no universes possible
    else -- every val goes into every permutation of slots
        let x = (zip vals <$> permutations slots)
         in fmap (\(a,b) -> (b,a)) <$> x

type Layout = Map XY Int

layout :: Map Int [Int] -> [Int] -> Layout -> [Layout]
-- frontier is the list of nodes which are dealt with but not yet expanded
layout _ frontier@[] acc = [acc]
layout connections frontier@(n:ns) acc =
    -- whats my current position of the next frontier node (probably slow)
    let position node = fromMaybe (error "oops") $ fst <$> find ((== node) . snd) (Map.toList acc)
        current = position n
        -- list of my neighbours, and the ones that are already placed into the layout
        all_neighbours = fromMaybe [] $ Map.lookup n connections -- could be empty
        placed_neighbours = filter (`elem` Map.elems acc) all_neighbours
        -- find all open positions available
        slots = filter (not . (`Map.member` acc)) $ compass current
        -- for any neighbours which are already in the acc, are they next to me?
        dealt = and $ (\(nb :: Int) -> (position nb) `elem` (compass current)) <$> placed_neighbours

        -- recurse on layout for every combination
        x = if dealt then join $ (\(universe :: [(XY, Int)]) ->
                            layout connections (ns ++ (snd <$> universe)) (Map.union acc (Map.fromList universe))
                            ) <$> (fit (all_neighbours \\ placed_neighbours) slots)
                     else []
     in x

part1 :: IO Int
part1 = do
    i :: [(Int,Int)] <- input
    -- should order the input by highest connected first
    let toMap l = Map.fromListWith (++) $ [(a,[b]) | (a,b) <- l ++ (swap <$> l)]
    let connections :: Map Int [Int] = toMap i

    let first = head (Map.toList connections)
    let z = layout connections [(fst first)] (Map.singleton (0,0) (fst first))
    let solution = head (drop 3 z)

    -- find the central element
    let x@(minx,maxx) = (minimum (fst <$> Map.keys solution), maximum (fst <$> Map.keys solution))
    let y@(miny,maxy) = (minimum (snd <$> Map.keys solution), maximum (snd <$> Map.keys solution))

    let centre = fromMaybe (error "bang") $ Map.lookup ((maxx+minx) `div` 2,(maxy+miny) `div` 2) solution
    pure centre
part2 :: IO XY
part2 = do
    i :: [(Int,Int)] <- input
    -- should order the input by highest connected first
    let toMap l = Map.fromListWith (++) $ [(a,[b]) | (a,b) <- l ++ (swap <$> l)]
    let connections :: Map Int [Int] = toMap i

    let starting = Map.fromList [((47,30), 1), ((29,59), 2), ((56,35), 3)]
    let z = layout connections [1, 2, 3] starting
    let solution = head z

    let s = fst <$> fromMaybe (error "bang") $ find ((== 2026) . snd) (Map.toList solution)

    pure s
