{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.LoaderSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Licensure.Loader
import Path (absfile)
import Test.Syd

spec :: Spec
spec =
  describe "traceLoads" $ do
    it "loads the interpreter, and what is needed from the DT_RUNPATH, and then the directory of the interpreter" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], [absfile|/nix/store/h-glibc/lib/ld-linux.so.2|]),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], [absfile|/nix/store/h-glibc/lib/libc.so.6|]),
                  ([absfile|/nix/store/h-z/lib/libz.so.1|], [absfile|/nix/store/h-z/lib/libz.so.1.3|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libz.so.1", "libc.so.6"] "/nix/store/h-z/lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld-linux.so.2"))),
                  ([absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], Right (ElfObject [] "" "" (Just "ld-linux.so.2") Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], Right (ElfObject [] "" "" (Just "libc.so.6") Nothing)),
                  ([absfile|/nix/store/h-z/lib/libz.so.1.3|], Right (ElfObject ["libc.so.6"] "" "" (Just "libz.so.1") Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], [absfile|/nix/store/h-glibc/lib/libc.so.6|], [absfile|/nix/store/h-z/lib/libz.so.1.3|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "searches the DT_RPATH of what loaded a library without a DT_RUNPATH, with $ORIGIN as the directory of the object that names it" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-app/lib/libplugin.so|], [absfile|/nix/store/h-app/lib/libplugin.so|]),
                  ([absfile|/nix/store/h-app/lib/libhelper.so|], [absfile|/nix/store/h-app/lib/libhelper.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libplugin.so"] "" "$ORIGIN/../lib" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/lib/libplugin.so|], Right (ElfObject ["libhelper.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/lib/libhelper.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-app/lib/libplugin.so|], [absfile|/nix/store/h-app/lib/libhelper.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "falls back to every library of the runtime closure of the name needed, then to one the system provides, and else says it is found nowhere" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.empty,
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/lib/libplugin.so|], Right (ElfObject ["libchained.so", "libGL.so.1", "libmissing.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-one/lib/libchained.so|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-two/lib/libchained.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.fromList [("libchained.so", [[absfile|/nix/store/h-one/lib/libchained.so|], [absfile|/nix/store/h-two/lib/libchained.so|]])],
            loaderInputsSystemLibraries = Set.fromList ["libGL.so.1"]
          }
        [[absfile|/nix/store/h-app/lib/libplugin.so|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-one/lib/libchained.so|], [absfile|/nix/store/h-two/lib/libchained.so|]],
            loadedSystemLibraries = Set.fromList ["libGL.so.1"],
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-app/lib/libplugin.so|] "libmissing.so" "::"]
          }

    it "takes a library already loaded by its soname to be what is needed by that name" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["liba.so", "libb.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject [] "" "" (Just "libb.so") Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "says what it cannot read" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.empty,
            loaderInputsObjects = Map.fromList [([absfile|/nix/store/h-app/bin/app|], Left (ElfReadErrorDynamicSection "truncated"))],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.empty,
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemUnreadable [absfile|/nix/store/h-app/bin/app|] (ElfReadErrorDynamicSection "truncated")]
          }
