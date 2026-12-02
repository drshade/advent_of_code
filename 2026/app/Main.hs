{-# LANGUAGE ExtendedDefaultRules #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

module Main where

import qualified Day01
import qualified Day02
import           Fancy
import           System.IO (BufferMode (NoBuffering), hSetBuffering, stdout)

main :: IO ()
main = do
    validatePar $(
        solutions
        [ 'Day01.part1 ==> 206750750
        , 'Day01.part2 ==> 25145320
        -- , 'Day02.part1 ==> "Tom"
        -- , 'Day02.part2 ==> "Bob"
        ])
