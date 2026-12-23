{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.StoreSpec (spec) where

import Licensure.Records.Store
import Test.Syd

spec :: Spec
spec = do
  describe "isInStore" $
    it "takes a path to be in a store directory where it is under it" $
      map (isInStore (StoreDir "/nix/store")) ["/nix/store/0123456789abcdefghijklmnopqrstuv-foo", "/nix/store", "/nix/storage/foo", "/build/foo"]
        `shouldBe` [True, False, False, False]

  describe "stripHash" $
    it "takes the hash and the dash after it off the last part of a path, as nixpkgs' stripHash does" $
      map
        stripHash
        [ "/nix/store/0123456789abcdefghijklmnopqrstuv-ghc-9.12.4",
          "/nix/store/0123456789abcdefghijklmnopqrstuv-vendor/",
          "0123456789abcdefghijklmnopqrstuv-crate",
          "/build/source",
          "/nix/store/0123456789ABCDEFGHIJKLMNOPQRSTUV-upper"
        ]
        `shouldBe` ["ghc-9.12.4", "vendor", "crate", "source", "0123456789ABCDEFGHIJKLMNOPQRSTUV-upper"]

  describe "withoutStoreHashes" $
    it "replaces the hash of every store path in the store directory by e's, and nothing else" $
      withoutStoreHashes
        (StoreDir "/gnu/store")
        "/gnu/store/0123456789abcdefghijklmnopqrstuv-a /gnu/store/short-b /nix/store/0123456789abcdefghijklmnopqrstuv-c /gnu/store/0123456789ABCDEFGHIJKLMNOPQRSTUV-d /gnu/store/0123456789abcdefghijklmnopqrstuv"
        `shouldBe` "/gnu/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-a /gnu/store/short-b /nix/store/0123456789abcdefghijklmnopqrstuv-c /gnu/store/0123456789ABCDEFGHIJKLMNOPQRSTUV-d /gnu/store/0123456789abcdefghijklmnopqrstuv"

  describe "isStoreHash" $
    it "takes 32 digits and lowercase letters for a hash, and nothing else" $
      map
        isStoreHash
        [ "0123456789abcdefghijklmnopqrstuz",
          "0123456789abcdefghijklmnopqrstu",
          "0123456789abcdefghijklmnopqrstuvw",
          "0123456789abcdefghijklmnopqrst+v",
          "0123456789abcdefghijklmnopqrst:v",
          "0123456789abcdefghijklmnopqrst`v",
          "0123456789abcdefghijklmnopqrst{v"
        ]
        `shouldBe` [True, False, False, False, False, False, False]
