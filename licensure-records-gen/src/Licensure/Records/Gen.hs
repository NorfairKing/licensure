{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Generators of what licensure-records writes.
module Licensure.Records.Gen () where

import Data.GenValidity (GenValid (..), genValidStructurallyWithoutExtraChecking, shrinkValidStructurallyWithoutExtraFiltering)
import Data.GenValidity.Text ()
import Licensure.Records

instance GenValid Record where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
