{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.Store.ElfSpec (spec) where

import Licensure.Store.Elf
import Licensure.Store.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "parseElfClass" $
    it "takes 32-bit and 64-bit files as readelf names them, and keeps any other as written" $
      map parseElfClass ["ELF32", "ELF64", "none", ""]
        `shouldBe` [ElfClass32, ElfClass64, ElfClassOther "none", ElfClassOther ""]

  describe "renderElfClass" $
    it "writes each class as readelf names it" $
      map renderElfClass [ElfClass32, ElfClass64, ElfClassOther "none"]
        `shouldBe` ["ELF32", "ELF64", "none"]

  genValidSpec @ElfObject
  genValidSpec @ElfTarget
  genValidSpec @ElfMachine
  genValidSpec @ElfReadError

  describe "ElfClass" $ do
    genValidSpec @ElfClass

    it "is valid only as readelf would name it, so that it reads back as written" $
      map isValid [ElfClass32, ElfClassOther "none", ElfClassOther "ELF32", ElfClassOther "ELF64"]
        `shouldBe` [True, True, False, False]
