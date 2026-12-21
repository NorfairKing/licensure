{-# LANGUAGE DeriveGeneric #-}

module Licensure.Store.StorePath
  ( StorePath (..),
  )
where

import Autodocodec
import Data.Text (Text)
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A path in the Nix store, kept as the text Nix wrote rather than parsed.
newtype StorePath = StorePath {unStorePath :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity StorePath

instance HasCodec StorePath where
  codec = dimapCodec StorePath unStorePath codec
