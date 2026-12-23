{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Generators of what licensure-records writes.
module Licensure.Records.Gen () where

import Data.GenValidity (GenValid (..), genValidStructurallyWithoutExtraChecking, shrinkValidStructurallyWithoutExtraFiltering)
import Data.GenValidity.Text ()
import Licensure.Records
import Licensure.Records.Fingerprint

instance GenValid Record where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

-- | Filters by validity, because only a file whose mode changed can keep its
-- contents.
instance GenValid ChangedFile

instance GenValid ContentsChange where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

-- | Filters by validity, because a mode that switched differs from what it
-- was.
instance GenValid ModeChange

instance GenValid Executable where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Fingerprint where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Sha256 where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
