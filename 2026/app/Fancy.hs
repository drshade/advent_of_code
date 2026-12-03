module Fancy where

import           Control.Concurrent.Async   (mapConcurrently_)
import           GHC.Clock                  (getMonotonicTime)
import           Language.Haskell.TH        (Exp, Name, Q, listE, nameBase,
                                             nameModule, varE)
import           Language.Haskell.TH.Syntax (Lift)
import           Prelude                    hiding (check, reset)
import           System.Console.ANSI        (Color (..), ColorIntensity (..),
                                             ConsoleLayer (Foreground),
                                             SGR (Reset, SetColor), setSGRCode)
import           System.Console.Regions     (ConsoleRegion,
                                             RegionLayout (Linear),
                                             displayConsoleRegions,
                                             finishConsoleRegion,
                                             getConsoleRegion,
                                             openConsoleRegion,
                                             setConsoleRegion)

data Solution = forall a. (Eq a, Show a, NFData a) =>
    Solution
    { day      :: String
    , part     :: String
    , solver   :: IO a
    , expected :: a
    }

(==>) :: Lift b => Name -> b -> Q Exp
(==>) name answer = [| Solution (fromMaybe "huh" (nameModule name)) (nameBase name) $(varE name) answer |]
infix 1 ==>

solutions :: [Q Exp] -> Q Exp
solutions ss = [| $(listE ss) |]

-- Runs validation in parallel - multi-threaded and updates the console region cleverly
validate :: [Solution] -> IO ()
validate ss =
    displayConsoleRegions $ do
        mainRegion <- openConsoleRegion Linear
        regions <- setupRegions
        setConsoleRegion mainRegion (blue <> "Running all ..." <> reset)
        start <- getMonotonicTime
        mapConcurrently_ (uncurry run) $ zip regions ss
        end <- getMonotonicTime
        finishRegions regions
        finishConsoleRegion mainRegion (blue <> printf "Running all took %.1fms" ((end - start) * 1000) <> reset)
    where
        setupRegions :: IO [ConsoleRegion]
        setupRegions = traverse (const $ openConsoleRegion Linear) ss
        finishRegions :: [ConsoleRegion] -> IO ()
        finishRegions regions = traverse_ (\reg -> getConsoleRegion reg >>= finishConsoleRegion reg) regions
        run :: ConsoleRegion -> Solution -> IO ()
        run region (Solution { day,  part,  solver,  expected}) = do
            setConsoleRegion region (blue <> day <> " " <> part <> reset <> " => "
                                    <> yellow <> "Checking..."
                                    <> reset)
            start <- getMonotonicTime
            result <- evaluate . force =<< solver -- evaluate now, and force the whole answer - not just head
            end <- getMonotonicTime
            setConsoleRegion region (blue <> day <> " " <> part <> reset <> " => "
                                    <> (if result == expected then (blue <> "Correct " <> yellow <> printf "(%.1fms)" ((end - start) * 1000))
                                                              else (red <> "Failed!"))
                                    <> reset)
        red = setSGRCode [SetColor Foreground Vivid Red]
        yellow = setSGRCode [SetColor Foreground Vivid Yellow]
        blue = setSGRCode [SetColor Foreground Vivid Blue]
        reset = setSGRCode [Reset]

