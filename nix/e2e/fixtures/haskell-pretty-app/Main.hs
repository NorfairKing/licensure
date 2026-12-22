module Main (main) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as Pretty
import qualified Data.ByteString.Lazy.Char8 as LB8

main :: IO ()
main = LB8.putStrLn (Pretty.encodePretty (JSON.toJSON [1 :: Int]))
