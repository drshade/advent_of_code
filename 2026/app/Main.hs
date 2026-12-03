{-# LANGUAGE ExtendedDefaultRules #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

module Main where

import qualified Day01
import qualified Day02
import qualified Day03
import           Fancy

main :: IO ()
main = do
    validate $(
        solutions
        [ 'Day01.part1 ==> 206750750
        , 'Day01.part2 ==> 25145320
        , 'Day02.part1 ==> 3362
        , 'Day02.part2 ==> 5509
        , 'Day03.part1 ==> 273
        , 'Day03.part2 ==> 972
        ])
