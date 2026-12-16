{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.LoaderSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Licensure.Loader
import Path (absfile)
import Test.Syd

spec :: Spec
spec = do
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

    it "hands the DT_RPATH of what has no DT_RUNPATH on to what it loads, but not its DT_RUNPATH" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-a/lib/libb.so|], [absfile|/nix/store/h-a/lib/libb.so|]),
                  ([absfile|/nix/store/h-c/lib/libc2.so|], [absfile|/nix/store/h-c/lib/libc2.so|]),
                  ([absfile|/nix/store/h-c/lib/libd.so|], [absfile|/nix/store/h-c/lib/libd.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["liba.so"] "" "/nix/store/h-a/lib" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject ["libb.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libb.so|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-other/bin/other|], Right (ElfObject ["libc2.so"] "/nix/store/h-c/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-c/lib/libc2.so|], Right (ElfObject ["libd.so"] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|], [absfile|/nix/store/h-other/bin/other|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/libb.so|], [absfile|/nix/store/h-c/lib/libc2.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-c/lib/libc2.so|] "libd.so" "::"]
          }

    it "searches the directory of the program interpreter last, finds what is named by its path, and takes ${ORIGIN} and . and .. as the file system does" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-glibc/lib/ld.so|]),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], [absfile|/nix/store/h-glibc/lib/libc.so.6|]),
                  ([absfile|/nix/store/h-app/lib/libown.so|], [absfile|/nix/store/h-app/lib/libown.so|]),
                  ([absfile|/nix/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x/lib/libx.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libc.so.6", "libown.so", "/nix/store/h-x/./lib/libx.so"] "${ORIGIN}/../lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/lib/libown.so|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-x/lib/libx.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-glibc/lib/libc.so.6|], [absfile|/nix/store/h-app/lib/libown.so|], [absfile|/nix/store/h-x/lib/libx.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "says where it looked for what it finds nowhere: the DT_RPATH, what it inherits, and the directory of the program interpreter" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-glibc/lib/ld.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libmissing.so"] "" "/nix/store/h-a/lib" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc/lib/ld.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libmissing.so" "/nix/store/h-a/lib::/nix/store/h-glibc/lib"]
          }

    it "takes what a library loaded after it has as its soname to be what was needed by that name, rather than every library of the runtime closure of that name" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-y/lib/liby.so|], [absfile|/nix/store/h-y/lib/liby.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libx.so", "liby.so"] "/nix/store/h-y/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-y/lib/liby.so|], Right (ElfObject [] "" "" (Just "libx.so") Nothing)),
                  ([absfile|/nix/store/h-other/lib/libx.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.fromList [("libx.so", [[absfile|/nix/store/h-other/lib/libx.so|]])],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-y/lib/liby.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "says which file it is asked to load that is no ELF file it can load" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.empty,
            loaderInputsObjects = Map.empty,
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.empty,
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/app|]]
          }

    it "traces what the interpreter, and what falls back to the libraries of the runtime closure, load in turn, from the directory of the interpreter, and each file once" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-glibc/lib/ld.so|]),
                  ([absfile|/nix/store/h-glibc/lib/libinterp.so|], [absfile|/nix/store/h-glibc/lib/libinterp.so|]),
                  ([absfile|/nix/store/h-glibc/lib/libfbdep.so|], [absfile|/nix/store/h-glibc/lib/libfbdep.so|]),
                  ([absfile|/nix/store/h-a/lib/libshared.so|], [absfile|/nix/store/h-a/lib/libshared.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libshared.so", "libfb1.so", "libfb2.so", "libGL.so.1", "libmissing.so"] "/nix/store/h-a/lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-app/bin/other|], Right (ElfObject ["libshared.so"] "/nix/store/h-a/lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject ["libinterp.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libinterp.so|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libfbdep.so|], Right (ElfObject [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libshared.so|], Right (ElfObject ["libgone.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-one/lib/libfb1.so|], Right (ElfObject ["libfbdep.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-two/lib/libfb2.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries =
              Map.fromList
                [ ("libfb1.so", [[absfile|/nix/store/h-one/lib/libfb1.so|]]),
                  ("libfb2.so", [[absfile|/nix/store/h-two/lib/libfb2.so|]])
                ],
            loaderInputsSystemLibraries = Set.fromList ["libGL.so.1"]
          }
        [[absfile|/nix/store/h-app/bin/app|], [absfile|/nix/store/h-app/bin/other|]]
        `shouldBe` Loaded
          { loadedFiles =
              Set.fromList
                [ [absfile|/nix/store/h-glibc/lib/ld.so|],
                  [absfile|/nix/store/h-glibc/lib/libinterp.so|],
                  [absfile|/nix/store/h-glibc/lib/libfbdep.so|],
                  [absfile|/nix/store/h-a/lib/libshared.so|],
                  [absfile|/nix/store/h-one/lib/libfb1.so|],
                  [absfile|/nix/store/h-two/lib/libfb2.so|]
                ],
            loadedSystemLibraries = Set.fromList ["libGL.so.1"],
            loadedProblems =
              [ LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libmissing.so" "/nix/store/h-a/lib:/nix/store/h-glibc/lib",
                LoadProblemNotFound [absfile|/nix/store/h-a/lib/libshared.so|] "libgone.so" "/nowhere:/nix/store/h-glibc/lib"
              ]
          }

    it "hands on the DT_RPATH it was searched with, but searches only the DT_RUNPATH and the directory of the interpreter of what has one" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-a/lib/libb.so|], [absfile|/nix/store/h-a/lib/libb.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["liba.so"] "" "$ORIGIN/../../h-a/lib" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject ["libb.so"] "/nowhere" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-a/lib/liba.so|] "libb.so" "/nowhere:"]
          }

    it "keeps what a library has as its soname for what loads after it, whether or not that has one" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-b/lib/libb.so|], [absfile|/nix/store/h-b/lib/libb.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["liba.so", "libb.so"] "/nix/store/h-a/lib:/nix/store/h-b/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject [] "" "" (Just "libz.so") Nothing)),
                  ([absfile|/nix/store/h-b/lib/libb.so|], Right (ElfObject ["libz.so"] "/nowhere" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-b/lib/libb.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "finds a path that names a directory twice over, and traces the roots after one it cannot load" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-x/lib/libx.so|], [absfile|/nix/store/h-x/lib/libx.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["/nix/store/h-x//lib/libx.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-x/lib/libx.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/script|], [absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-x/lib/libx.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/script|]]
          }

    it "goes on past what it has traced already, cannot load or cannot read, keeping what is unresolved, and falls back for each unresolved name in turn" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-y/lib/liby.so|], [absfile|/nix/store/h-y/lib/liby.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["libfb.so", "libx.so", "liby.so"] "/nix/store/h-y/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-y/lib/liby.so|], Right (ElfObject [] "" "" (Just "libx.so") Nothing)),
                  ([absfile|/nix/store/h-one/lib/libfb.so|], Right (ElfObject ["libdeep.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/bin/broken|], Left (ElfReadErrorProgramHeaders "truncated")),
                  ([absfile|/nix/store/h-other/bin/other|], Right (ElfObject ["libmissing.so"] "" "$ORIGIN/../lib" Nothing Nothing))
                ],
            loaderInputsLibraries =
              Map.fromList
                [ ("libfb.so", [[absfile|/nix/store/h-one/lib/libfb.so|]]),
                  ("libx.so", [[absfile|/nix/store/h-x/lib/libx.so|]])
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [ [absfile|/nix/store/h-app/bin/app|],
          [absfile|/nix/store/h-app/bin/app|],
          [absfile|/nix/store/h-app/bin/script|],
          [absfile|/nix/store/h-app/bin/broken|],
          [absfile|/nix/store/h-other/bin/other|]
        ]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-y/lib/liby.so|], [absfile|/nix/store/h-one/lib/libfb.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems =
              [ LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/script|],
                LoadProblemUnreadable [absfile|/nix/store/h-app/bin/broken|] (ElfReadErrorProgramHeaders "truncated"),
                LoadProblemNotFound [absfile|/nix/store/h-other/bin/other|] "libmissing.so" "/nix/store/h-other/bin/../lib::",
                LoadProblemNotFound [absfile|/nix/store/h-one/lib/libfb.so|] "libdeep.so" "/nowhere:"
              ]
          }

    it "takes a library loaded already by the soname needed over one of that name it would find" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-a/lib/libb.so|], [absfile|/nix/store/h-a/lib/libb.so|]),
                  ([absfile|/nix/store/h-z/lib/libz.so|], [absfile|/nix/store/h-z/lib/libz.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject ["liba.so", "libb.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject [] "" "" (Just "libz.so") Nothing)),
                  ([absfile|/nix/store/h-a/lib/libb.so|], Right (ElfObject ["libz.so"] "/nix/store/h-z/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-z/lib/libz.so|], Right (ElfObject [] "" "" Nothing Nothing))
                ],
            loaderInputsLibraries = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/libb.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

  describe "renderLoadProblem" $
    it "says what the dynamic loader cannot load, and where it looked" $
      map
        renderLoadProblem
        [ LoadProblemUnreadable [absfile|/nix/store/h-app/bin/app|] (ElfReadErrorDynamicSection "no dynamic section"),
          LoadProblemUnreadable [absfile|/nix/store/h-app/bin/app|] (ElfReadErrorProgramHeaders "no program headers"),
          LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/app|],
          LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libGL.so.1" "/nix/store/h-a/lib:"
        ]
        `shouldBe` [ "readelf could not read /nix/store/h-app/bin/app so what it makes the dynamic loader load cannot be found: no dynamic section",
                     "readelf could not read /nix/store/h-app/bin/app so what it makes the dynamic loader load cannot be found: no program headers",
                     "/nix/store/h-app/bin/app is loaded, but is no ELF file of the runtime closure that the dynamic loader can load.",
                     "/nix/store/h-app/bin/app needs libGL.so.1, which is in none of: /nix/store/h-a/lib:. If the system it runs on provides it, say why in systemLibraries.\"libGL.so.1\"."
                   ]
