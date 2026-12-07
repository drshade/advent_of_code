module Day07 where

import qualified Data.Map             as Map
import           Data.SBV             (AlgReal, constrain, getModelValue, sReal,
                                       sat, (.==))
import           Handy
import           Prelude              hiding (some, try)
import           Text.Megaparsec
import           Text.Megaparsec.Char

data Location = At String XY | Delta String XY String | Between String String String
    deriving (Show)

input :: IO [Location]
input = parse' (p `endBy` newline <* eof) <$> puzzle Main 2026 7
    where p = do
            let name :: Parser' String = some letterChar
            let xy :: Parser' XY = (,) <$> num <* char ',' <*> num
            let axis :: Parser' Int = choice [ char '+' *> num, negativenum ]
            let delta :: Parser' XY = (,) <$> (axis <* char ',') <*> axis
            choice $ try <$>
                [ At <$> name <*> (string " is at " *> xy)
                , Delta <$> name <*> (string " is " *> delta) <*> (string " from " *> name)
                , Between <$> name <*> (string " is between " *> name) <*> (string " and " *> name)
                ]

-- converted to maybe monad for part2 where we need to resolve potentially
-- missing entries (which turned out to be not useful)
resolve :: [Location] -> String -> Maybe XY
resolve locs thing = do
    location <- find (\t -> getName t == thing) locs
    case location of
        At _ xy -> pure xy
        Delta _ xy other -> do
            other' <- resolve locs other
            pure $ addXY xy $ other'
        Between _ other1 other2 -> do
            other1' <- resolve locs other1
            other2' <- resolve locs other2
            let (dx,dy) = addXY other1' other2'
             in pure (dx `div` 2, dy `div` 2)
    where getName = \case At n _ -> n; Delta n _ _ -> n; Between n _ _ -> n


part1, part2 :: IO XY
part1 = do
    locations <- input
    pure $ fromMaybe (error "oops") $ resolve locations "SHOVEL"

part2 = do
    locations <- input

    result <- sat $ do
        -- Build up each variable (x&y) for each unique name
        let allnames = nub $ concatMap (\case At n _ -> [n]; Delta n _ o -> [n,o]; Between n o1 o2 -> [n,o1,o2]) locations

        vars <- Map.fromList <$> for allnames (\name -> do
                -- add x & y coord for each name
                x <- sReal (name <> "_x")
                y <- sReal (name <> "_y")
                pure (name, (x,y))
            )

        -- Build up constraints for each location in the input
        for_ locations (\case
                At name (x,y) -> do
                    let (nx,ny) = vars Map.! name
                    constrain $ nx .== fromIntegral x
                    constrain $ ny .== fromIntegral y
                Delta name (x,y) other -> do
                    let (nx,ny) = vars Map.! name
                    let (ox,oy) = vars Map.! other
                    constrain $ nx .== ox + fromIntegral x
                    constrain $ ny .== oy + fromIntegral y
                Between name this that -> do
                    let (nx,ny) = vars Map.! name
                    let (sx,sy) = vars Map.! this
                    let (tx,ty) = vars Map.! that
                    constrain $ 2 * nx .== sx + tx
                    constrain $ 2 * ny .== sy + ty
            )

    let x = fromMaybe (error "oops") $ round . toRational @AlgReal <$> getModelValue "X_x" result
    let y = fromMaybe (error "oops") $ round . toRational @AlgReal <$> getModelValue "X_y" result

    pure (x,y)
