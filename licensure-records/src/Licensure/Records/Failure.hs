module Licensure.Records.Failure (RecordsFailure (..)) where

import Control.Exception (Exception)

-- | Why licensure-records cannot write what it was asked to.
newtype RecordsFailure = RecordsFailure String
  deriving (Show, Eq)

instance Exception RecordsFailure
