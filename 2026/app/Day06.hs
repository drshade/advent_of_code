module Day06 where

import qualified Data.Map             as Map
import           Handy
import           Prelude              hiding (some)
import           Text.Megaparsec
import           Text.Megaparsec.Char

input :: IO [(Int,Int)]
input = parse' (join <$> p `endBy` newline <* eof) <$> puzzle Main 2026 06
    where p = do from <- num <* char '-'
                 to <- num `sepBy` (char ',')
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
layout _ [] acc = [acc]
-- frontier is the list of nodes which are placed in acc but not yet expanded
layout connections _frontier@(n:ns) acc =
    -- whats my current position of the next frontier node (probably slow)
    let position node = fromMaybe (error "oops") $ fst <$> find ((== node) . snd) (Map.toList acc)
        current = position n
        -- list of my neighbours, and the ones that are already placed into the layout
        neighbours = fromMaybe [] $ Map.lookup n connections -- could be empty
        placed = filter (`elem` Map.elems acc) neighbours
        -- for any neighbours which are already in the acc, are they next to me?
        viable = and $ ((`elem` (compass current)). position) <$> placed
        -- find all open positions available
        slots = filter (not . (`Map.member` acc)) $ compass current
     in if not viable then [] -- impossible universe
            -- recurse on layout for every combination
            else join $ (\(universe :: [(XY, Int)]) ->
                            layout connections (ns ++ (snd <$> universe)) (Map.union acc (Map.fromList universe))
                        ) <$> (fit (neighbours \\ placed) slots)

part1 :: IO Int
part1 = do
    i :: [(Int,Int)] <- input
    -- 1-2 also means 2-1, so append all the inverses too
    let connections = Map.fromListWith (++) $ [(a,[b]) | (a,b) <- i ++ (swap <$> i)]

    -- Start with the first node and place him at (0,0)
    let node = head (Map.toList connections)
    let layouts = layout connections [(fst node)] (Map.singleton (0,0) (fst node))
    let solution = head layouts

    -- find the central element
    let (minx,maxx) = (minimum (fst <$> Map.keys solution), maximum (fst <$> Map.keys solution))
    let (miny,maxy) = (minimum (snd <$> Map.keys solution), maximum (snd <$> Map.keys solution))

    pure $ fromMaybe (error "bang") $ Map.lookup ((maxx+minx) `div` 2,(maxy+miny) `div` 2) solution

part2 :: IO XY
part2 = do
    i :: [(Int,Int)] <- input
    -- 1-2 also means 2-1, so append all the inverses too
    let connections = Map.fromListWith (++) $ [(a,[b]) | (a,b) <- i ++ (swap <$> i)]

    -- Put the first 3 nodes into the layout
    let starting = Map.fromList [((47,30), 1), ((29,59), 2), ((56,35), 3)]
    let layouts = layout connections [1, 2, 3] starting
    let solution = head layouts

    -- Find the position of the element called 2026
    pure $ fst <$> fromMaybe (error "bang") $ find ((== 2026) . snd) (Map.toList solution)
