module Main (main) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.ByteString.Lazy as LB

main :: IO ()
main = LB.putStr (JSON.encodePretty (JSON.toJSON [1 :: Int]))
