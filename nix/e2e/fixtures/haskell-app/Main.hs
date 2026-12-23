module Main (main) where

import qualified Data.Set as Set

main :: IO ()
main = Set.size (Set.fromList [1 :: Int]) `seq` pure ()
