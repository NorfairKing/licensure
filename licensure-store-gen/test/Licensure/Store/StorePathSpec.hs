{-# LANGUAGE TypeApplications #-}

module Licensure.Store.StorePathSpec (spec) where

import Licensure.Store.Gen ()
import Licensure.Store.StorePath
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = genValidSpec @StorePath
