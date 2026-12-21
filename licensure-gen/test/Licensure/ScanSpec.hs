{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.ScanSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure.Manifest (StorePath (..))
import Licensure.Scan
import Licensure.Store.Scan (Kind (..), ScannedFile (..), StaticArchive (..), StorePathScan (..))
import Path (absfile, fromAbsDir, reldir, relfile, (</>))
import Path.IO (copyDirRecur')
import Test.Syd
import Test.Syd.Path

spec :: Spec
spec = do
  describe "scanStore" $
    tempDirSpec "licensure-scan" $ do
      it "takes a store path that holds only a static archive or a Rust library to hold object code, because those hold ELF files, as the README says of what is shipped" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/static-archives|] tmp
        let archive = tmp </> [reldir|store/h-archive|]
        let rlib = tmp </> [reldir|store/h-rlib|]
        let storePaths = map (StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir) [archive, rlib]
        scan <-
          scanStore
            ScanInputs
              { scanInputsClosure = storePaths,
                scanInputsTraced = Set.empty,
                scanInputsScans = Map.empty,
                scanInputsStaticArchives = Map.empty,
                scanInputsPackageOutputs = [],
                scanInputsSystemLibraries = Set.empty
              }
        closureScanObject scan `shouldBe` Set.fromList storePaths

      it "takes what a scan made beforehand says of a store path rather than reading it, and reads no file again whose kind a scan says" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/scan/scans-given|] tmp
        let unscanned = tmp </> [reldir|store/h-w|]
        let unscannedPath = StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir unscanned)))
        let scannedPath = StorePath (Text.pack (fromAbsDir (tmp </> [reldir|store/h-gone|])))
        let given =
              StorePathScan
                { storePathScanStorePath = scannedPath,
                  storePathScanFiles =
                    [ ScannedFile
                        { scannedFilePath = tmp </> [relfile|store/h-gone/bin/run|],
                          scannedFileFile = unscanned </> [relfile|share/doc|],
                          scannedFileKind = KindScript
                        }
                    ],
                  storePathScanObjects = Map.empty
                }
        scan <-
          scanStore
            ScanInputs
              { scanInputsClosure = [scannedPath, unscannedPath],
                scanInputsTraced = Set.empty,
                scanInputsScans = Map.singleton scannedPath given,
                scanInputsStaticArchives = Map.singleton scannedPath StaticArchiveHeld,
                scanInputsPackageOutputs = [scannedPath, unscannedPath],
                scanInputsSystemLibraries = Set.empty
              }
        (closureScanScripts scan, closureScanStatic scan)
          `shouldBe` (Set.fromList [scannedPath, unscannedPath], Set.singleton scannedPath)

  describe "unscannedStorePaths" $
    it "takes the store paths of the runtime closure that no scan covers, in the order of the closure" $
      unscannedStorePaths (Map.fromList [(StorePath "/nix/store/h-b", ()), (StorePath "/nix/store/h-other", ())]) (map StorePath ["/nix/store/h-c", "/nix/store/h-b", "/nix/store/h-a"])
        `shouldBe` map StorePath ["/nix/store/h-c", "/nix/store/h-a"]

  describe "isObjectCode" $
    it "takes ELF files, static archives and bytecode to be object code, and scripts and other files not to be" $
      map isObjectCode [KindLoadableElf, KindOtherElf, KindStaticArchive, KindBytecode, KindScript, KindOther]
        `shouldBe` [True, True, True, True, False, False]

  describe "storePathOf" $ do
    it "takes the store path a file in the store is in" $
      map (storePathOf (Set.singleton "/nix/store/")) [[absfile|/nix/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x|], [absfile|/usr/lib/libx.so|]]
        `shouldBe` [Just (StorePath "/nix/store/h-x"), Just (StorePath "/nix/store/h-x"), Nothing]

    it "takes the store path a file is in, in a store elsewhere than /nix/store" $
      map (storePathOf (Set.singleton "/home/u/store/")) [[absfile|/home/u/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x/lib/libx.so|]]
        `shouldBe` [Just (StorePath "/home/u/store/h-x"), Nothing]

  describe "storeOf" $
    it "takes the directory of the store a store path is in" $
      map storeOf [StorePath "/nix/store/h-x", StorePath "/home/u/store/h-x"]
        `shouldBe` ["/nix/store/", "/home/u/store/"]

  describe "isSharedLibrary" $
    it "takes a file named as a shared library, versioned or not, for one" $
      map isSharedLibrary [[absfile|/s/lib/libx.so|], [absfile|/s/lib/libx.so.1.2|], [absfile|/s/lib/libx.a|], [absfile|/s/lib/libso.txt|]]
        `shouldBe` [True, True, False, False]
