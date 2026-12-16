{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.LateChangesSpec (spec) where

import qualified Data.ByteString as SB
import Licensure.Records
import Licensure.Records.Gen
import Licensure.Records.LateChanges
import Test.QuickCheck (forAll, listOf)
import Test.Syd

spec :: Spec
spec =
  describe "lateChanges" $ do
    it "records nothing where no script names a path in the store" $
      lateChanges
        "/nix/store"
        [ InstalledFile "$out/bin/plain" "#!/bin/sh\necho plain\n",
          InstalledFile "$out/bin/binary" "\DELELF /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-glibc/lib\n"
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles = [],
                         recordEditedFiles = Just []
                       },
                     []
                   )

    it "records a script that names a path in the store, adding it as it is installed with the hashes of store paths replaced" $
      lateChanges
        "/nix/store"
        [ InstalledFile "$out/bin/greet" "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash-5.3/bin/sh\necho greet\n",
          InstalledFile "$bin/bin/plain" "#!/bin/sh\necho plain\n"
        ]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles = ["$out/bin/greet"],
                         recordEditedFiles = Just ["$out/bin/greet"]
                       },
                     [ "--- /dev/null\n+++ b/$out/bin/greet\n@@ -0,0 +1,2 @@\n+#!/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-bash-5.3/bin/sh\n+echo greet\n"
                     ]
                   )

    it "records a script that names a path in the store only past its interpreter line" $
      lateChanges
        "/nix/store"
        [InstalledFile "$out/bin/run" "#!/bin/sh\nexec /nix/store/0123456789abcdefghijklmnopqrstuv-hello/bin/hello /nix/store/not-a-store-path\n"]
        `shouldBe` ( Record
                       { recordPatches = Just [],
                         recordFiles = ["$out/bin/run"],
                         recordEditedFiles = Just ["$out/bin/run"]
                       },
                     [ "--- /dev/null\n+++ b/$out/bin/run\n@@ -0,0 +1,2 @@\n+#!/bin/sh\n+exec /nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-hello/bin/hello /nix/store/not-a-store-path\n"
                     ]
                   )

    it "records exactly the scripts that name a path in the store" $
      forAll (listOf genInstalledFile) $ \files ->
        recordFiles (fst (lateChanges "/nix/store" files))
          `shouldBe` [ installedFilePath file
                     | file <- files,
                       "#!" `SB.isPrefixOf` installedFileContents file,
                       "/nix/store/" `SB.isInfixOf` installedFileContents file
                     ]
