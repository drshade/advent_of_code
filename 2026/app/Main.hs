{-# LANGUAGE ExtendedDefaultRules #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

module Main where

import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day06
import qualified Day07
import           Fancy

mainall :: IO ()
mainall = do
    validate $(
        solutions
        [ 'Day01.part1 ==> 206750750
        , 'Day01.part2 ==> 25145320
        , 'Day02.part1 ==> 3362
        , 'Day02.part2 ==> 5509
        , 'Day03.part1 ==> 273
        , 'Day03.part2 ==> 972
        , 'Day04.part1 ==> 8001
        , 'Day04.part2 ==> 1597
        , 'Day05.part1 ==> 23972
        , 'Day05.part2 ==> 41361389
        , 'Day06.part1 ==> 1555
        , 'Day06.part2 ==> (30,50)
        , 'Day07.part1 ==> (19882,18885)
        , 'Day07.part2 ==> (10222,15567)
        ])

main :: IO ()
main = mainall

