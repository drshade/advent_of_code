module Fancy where

import           Control.Concurrent.Async   (mapConcurrently_)
import           GHC.IO.Handle              (hSetBuffering)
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
import           System.IO                  (BufferMode (..), stdout)

data Solution = forall a. (Eq a, Show a) =>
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

-- Runs validation in serial - one after the next, single threaded
validate :: [Solution] -> IO ()
validate ss = do
    hSetBuffering stdout NoBuffering
    traverse_ check ss
    where check :: Solution -> IO ()
          check (Solution { day,  part,  solver,  expected}) = do
                putStr $ day <> "." <> part <> " -> "
                result <- evaluate =<< solver
                if result == expected then putStrLn "GOOD" else putStrLn "BAD"

-- Runs validation in parallel - multi-threaded and updates the console region cleverly
validatePar :: [Solution] -> IO ()
validatePar ss =
    displayConsoleRegions $ do
        regions <- setupRegions
        mapConcurrently_ (uncurry run) $ zip regions ss
        finishRegions regions
    where setupRegions :: IO [ConsoleRegion]
          setupRegions = traverse (const $ openConsoleRegion Linear) ss
          finishRegions :: [ConsoleRegion] -> IO ()
          finishRegions regions = traverse_ (\reg -> getConsoleRegion reg >>= finishConsoleRegion reg) regions
          run :: ConsoleRegion -> Solution -> IO ()
          run region (Solution { day,  part,  solver,  expected}) = do
            setConsoleRegion region (blue <> day <> " " <> part <> reset <> " => "
                                  <> yellow <> "Checking..."
                                  <> reset)
            result <- evaluate =<< solver -- evaluate now
            setConsoleRegion region (blue <> day <> " " <> part <> reset <> " => "
                                  <> if result == expected then (blue <> "Correct")
                                                           else (red <> "Failed!")
                                  <> reset)
          red = setSGRCode [SetColor Foreground Vivid Red]
          yellow = setSGRCode [SetColor Foreground Vivid Yellow]
          blue = setSGRCode [SetColor Foreground Vivid Blue]
          reset = setSGRCode [Reset]

