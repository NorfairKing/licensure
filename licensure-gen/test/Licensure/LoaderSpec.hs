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
  let x64 =
        ElfTarget
          { elfTargetClass = ElfClass64,
            elfTargetMachine = ElfMachine "Advanced Micro Devices X86-64"
          }
  describe "parseElfClass" $
    it "takes 32-bit and 64-bit files as readelf names them, and keeps any other as written" $
      map parseElfClass ["ELF32", "ELF64", "none", ""]
        `shouldBe` [ElfClass32, ElfClass64, ElfClassOther "none", ElfClassOther ""]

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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libz.so.1", "libc.so.6"] "/nix/store/h-z/lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld-linux.so.2"))),
                  ([absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], Right (ElfObject x64 [] "" "" (Just "ld-linux.so.2") Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], Right (ElfObject x64 [] "" "" (Just "libc.so.6") Nothing)),
                  ([absfile|/nix/store/h-z/lib/libz.so.1.3|], Right (ElfObject x64 ["libc.so.6"] "" "" (Just "libz.so.1") Nothing))
                ],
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libplugin.so"] "" "$ORIGIN/../lib" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/lib/libplugin.so|], Right (ElfObject x64 ["libhelper.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/lib/libhelper.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-app/lib/libplugin.so|], [absfile|/nix/store/h-app/lib/libhelper.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "takes what it finds nowhere to be what the system provides, where that is declared, and else says it is found nowhere, though a library of that name is elsewhere in the runtime closure" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.empty,
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/lib/libplugin.so|], Right (ElfObject x64 ["libchained.so", "libGL.so.1", "libmissing.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-one/lib/libchained.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-two/lib/libchained.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.fromList ["libGL.so.1"]
          }
        [[absfile|/nix/store/h-app/lib/libplugin.so|]]
        `shouldBe` Loaded
          { loadedFiles = Set.empty,
            loadedSystemLibraries = Set.fromList ["libGL.so.1"],
            loadedProblems =
              [ LoadProblemNotFound [absfile|/nix/store/h-app/lib/libplugin.so|] "libchained.so" "::",
                LoadProblemNotFound [absfile|/nix/store/h-app/lib/libplugin.so|] "libmissing.so" "::"
              ]
          }

    it "takes a library already loaded by its soname to be what is needed by that name" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so", "libb.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 [] "" "" (Just "libb.so") Nothing))
                ],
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so"] "" "/nix/store/h-a/lib" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 ["libb.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libb.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-other/bin/other|], Right (ElfObject x64 ["libc2.so"] "/nix/store/h-c/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-c/lib/libc2.so|], Right (ElfObject x64 ["libd.so"] "" "" Nothing Nothing))
                ],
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libc.so.6", "libown.so", "/nix/store/h-x/./lib/libx.so"] "${ORIGIN}/../lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-app/lib/libown.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-x/lib/libx.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libmissing.so"] "" "/nix/store/h-a/lib" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc/lib/ld.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libmissing.so" "/nix/store/h-a/lib::/nix/store/h-glibc/lib"]
          }

    it "does not take what a library loaded after it has as its soname to be what was needed by that name before" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-y/lib/liby.so|], [absfile|/nix/store/h-y/lib/liby.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libx.so", "liby.so"] "/nix/store/h-y/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-y/lib/liby.so|], Right (ElfObject x64 [] "" "" (Just "libx.so") Nothing)),
                  ([absfile|/nix/store/h-other/lib/libx.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-y/lib/liby.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libx.so" "/nix/store/h-y/lib:"]
          }

    it "says which file it is asked to load that is not an ELF file it can load" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.empty,
            loaderInputsObjects = Map.empty,
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.empty,
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/app|]]
          }

    it "traces what the interpreter loads in turn, from the directory of the interpreter, and says each problem once" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-glibc/lib/ld.so|]),
                  ([absfile|/nix/store/h-glibc/lib/libinterp.so|], [absfile|/nix/store/h-glibc/lib/libinterp.so|]),
                  ([absfile|/nix/store/h-a/lib/libshared.so|], [absfile|/nix/store/h-a/lib/libshared.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libshared.so", "libfb1.so", "libfb2.so", "libGL.so.1", "libmissing.so"] "/nix/store/h-a/lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-app/bin/other|], Right (ElfObject x64 ["libshared.so"] "/nix/store/h-a/lib" "" Nothing (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject x64 ["libinterp.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libinterp.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libshared.so|], Right (ElfObject x64 ["libgone.so"] "/nowhere" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.fromList ["libGL.so.1"]
          }
        [[absfile|/nix/store/h-app/bin/app|], [absfile|/nix/store/h-app/bin/other|]]
        `shouldBe` Loaded
          { loadedFiles =
              Set.fromList
                [ [absfile|/nix/store/h-glibc/lib/ld.so|],
                  [absfile|/nix/store/h-glibc/lib/libinterp.so|],
                  [absfile|/nix/store/h-a/lib/libshared.so|]
                ],
            loadedSystemLibraries = Set.fromList ["libGL.so.1"],
            loadedProblems =
              [ LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libfb1.so" "/nix/store/h-a/lib:/nix/store/h-glibc/lib",
                LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libfb2.so" "/nix/store/h-a/lib:/nix/store/h-glibc/lib",
                LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libmissing.so" "/nix/store/h-a/lib:/nix/store/h-glibc/lib",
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so"] "" "$ORIGIN/../../h-a/lib" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 ["libb.so"] "/nowhere" "" Nothing Nothing))
                ],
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so", "libb.so"] "/nix/store/h-a/lib:/nix/store/h-b/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 [] "" "" (Just "libz.so") Nothing)),
                  ([absfile|/nix/store/h-b/lib/libb.so|], Right (ElfObject x64 ["libz.so"] "/nowhere" "" Nothing Nothing))
                ],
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["/nix/store/h-x//lib/libx.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-x/lib/libx.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/script|], [absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-x/lib/libx.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/script|]]
          }

    it "goes on past what it has traced already, cannot load or cannot read" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.fromList [([absfile|/nix/store/h-y/lib/liby.so|], [absfile|/nix/store/h-y/lib/liby.so|])],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liby.so", "libx.so"] "/nix/store/h-y/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-y/lib/liby.so|], Right (ElfObject x64 [] "" "" (Just "libx.so") Nothing)),
                  ([absfile|/nix/store/h-app/bin/broken|], Left (ElfReadErrorProgramHeaders "truncated")),
                  ([absfile|/nix/store/h-other/bin/other|], Right (ElfObject x64 ["libmissing.so"] "" "$ORIGIN/../lib" Nothing Nothing))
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
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-y/lib/liby.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems =
              [ LoadProblemUnreadable [absfile|/nix/store/h-app/bin/broken|] (ElfReadErrorProgramHeaders "truncated"),
                LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/script|],
                LoadProblemNotFound [absfile|/nix/store/h-other/bin/other|] "libmissing.so" "/nix/store/h-other/bin/../lib::"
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
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so", "libb.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 [] "" "" (Just "libz.so") Nothing)),
                  ([absfile|/nix/store/h-a/lib/libb.so|], Right (ElfObject x64 ["libz.so"] "/nix/store/h-z/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-z/lib/libz.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/libb.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "traces each program with what it loads alone, as the dynamic loader loads each into a process of its own" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/libx.so|], [absfile|/nix/store/h-a/lib/libx.so|]),
                  ([absfile|/nix/store/h-b/lib/libx.so|], [absfile|/nix/store/h-b/lib/libx.so|]),
                  ([absfile|/nix/store/h-s/lib/libmid.so|], [absfile|/nix/store/h-s/lib/libmid.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-s/bin/p|], Right (ElfObject x64 ["libx.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-s/bin/q|], Right (ElfObject x64 ["libmid.so"] "/nix/store/h-s/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-s/lib/libmid.so|], Right (ElfObject x64 ["libx.so"] "/nix/store/h-b/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libx.so|], Right (ElfObject x64 [] "" "" (Just "libx.so") Nothing)),
                  ([absfile|/nix/store/h-b/lib/libx.so|], Right (ElfObject x64 [] "" "" (Just "libx.so") Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-s/bin/p|], [absfile|/nix/store/h-s/bin/q|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/libx.so|], [absfile|/nix/store/h-b/lib/libx.so|], [absfile|/nix/store/h-s/lib/libmid.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "says which program interpreter is not a file of the runtime closure, unless the system it runs on provides it" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles = Map.empty,
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 [] "" "" Nothing (Just "/lib64/ld-linux-x86-64.so.2"))),
                  ([absfile|/nix/store/h-app/bin/other|], Right (ElfObject x64 [] "" "" Nothing (Just "/lib/ld-linux.so.2")))
                ],
            loaderInputsSystemLibraries = Set.fromList ["ld-linux.so.2"]
          }
        [[absfile|/nix/store/h-app/bin/app|], [absfile|/nix/store/h-app/bin/other|]]
        `shouldBe` Loaded
          { loadedFiles = Set.empty,
            loadedSystemLibraries = Set.fromList ["ld-linux.so.2"],
            loadedProblems = [LoadProblemInterpreterNotFound [absfile|/nix/store/h-app/bin/app|] "/lib64/ld-linux-x86-64.so.2"]
          }

    it "searches on past a file of the name needed that is not an ELF file it can load, such as a linker script" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-dev/lib/libc.so|], [absfile|/nix/store/h-dev/lib/libc.so|]),
                  ([absfile|/nix/store/h-glibc/lib/libc.so|], [absfile|/nix/store/h-glibc/lib/libc.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libc.so"] "/nix/store/h-dev/lib:/nix/store/h-glibc/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libc.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc/lib/libc.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "keeps the sonames of what it has loaded as it loads more, whether or not that has one, or is not an ELF file it can load" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-a/lib/libnos.so|], [absfile|/nix/store/h-a/lib/libnos.so|]),
                  ([absfile|/nix/store/h-a/lib/libc.so|], [absfile|/nix/store/h-a/lib/libc.so|]),
                  ([absfile|/nix/store/h-x/data|], [absfile|/nix/store/h-x/data|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so", "libnos.so", "/nix/store/h-x/data", "libc.so", "libb.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 [] "" "" (Just "libb.so") Nothing)),
                  ([absfile|/nix/store/h-a/lib/libnos.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libc.so|], Right (ElfObject x64 [] "" "" (Just "libc.so") Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/libnos.so|], [absfile|/nix/store/h-a/lib/libc.so|], [absfile|/nix/store/h-x/data|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotLoadable [absfile|/nix/store/h-x/data|]]
          }

    it "takes a library traced as a root to be loaded by its own soname, for what it loads in turn, whatever its program interpreter" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-r/lib/libdep1.so|], [absfile|/nix/store/h-r/lib/libdep1.so|]),
                  ([absfile|/nix/store/h-r/lib/libdep2.so|], [absfile|/nix/store/h-r/lib/libdep2.so|]),
                  ([absfile|/nix/store/h-r/lib/libdep3.so|], [absfile|/nix/store/h-r/lib/libdep3.so|]),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-glibc/lib/ld.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-r/lib/libr1.so|], Right (ElfObject x64 ["libdep1.so"] "/nix/store/h-r/lib" "" (Just "libr1.so") Nothing)),
                  ([absfile|/nix/store/h-r/lib/libr2.so|], Right (ElfObject x64 ["libdep2.so"] "/nix/store/h-r/lib" "" (Just "libr2.so") (Just "/nix/store/h-glibc/lib/ld.so"))),
                  ([absfile|/nix/store/h-r/lib/libr3.so|], Right (ElfObject x64 ["libdep3.so"] "/nix/store/h-r/lib" "" (Just "libr3.so") (Just "/lib64/ld-linux-x86-64.so.2"))),
                  ([absfile|/nix/store/h-r/lib/libdep1.so|], Right (ElfObject x64 ["libr1.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-r/lib/libdep2.so|], Right (ElfObject x64 ["libr2.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-r/lib/libdep3.so|], Right (ElfObject x64 ["libr3.so"] "/nowhere" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/ld.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.fromList ["ld-linux-x86-64.so.2"]
          }
        [[absfile|/nix/store/h-r/lib/libr1.so|], [absfile|/nix/store/h-r/lib/libr2.so|], [absfile|/nix/store/h-r/lib/libr3.so|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-r/lib/libdep1.so|], [absfile|/nix/store/h-r/lib/libdep2.so|], [absfile|/nix/store/h-r/lib/libdep3.so|], [absfile|/nix/store/h-glibc/lib/ld.so|], [absfile|/nix/store/h-r/lib/libr1.so|], [absfile|/nix/store/h-r/lib/libr2.so|], [absfile|/nix/store/h-r/lib/libr3.so|]],
            loadedSystemLibraries = Set.fromList ["ld-linux-x86-64.so.2"],
            loadedProblems = []
          }

    it "traces what it found before what it finds nowhere, and goes on past a file it has traced already, cannot load or cannot read" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-a/lib/liba.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-a/lib/liba-again.so|], [absfile|/nix/store/h-a/lib/liba.so|]),
                  ([absfile|/nix/store/h-a/lib/libc.so|], [absfile|/nix/store/h-a/lib/libc.so|]),
                  ([absfile|/nix/store/h-a/lib/libd.so|], [absfile|/nix/store/h-a/lib/libd.so|]),
                  ([absfile|/nix/store/h-x/data|], [absfile|/nix/store/h-x/data|]),
                  ([absfile|/nix/store/h-x/broken|], [absfile|/nix/store/h-x/broken|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["liba.so", "liba-again.so", "/nix/store/h-x/data", "/nix/store/h-x/broken", "libc.so", "libmissing.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/liba.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-x/broken|], Left (ElfReadErrorDynamicSection "truncated")),
                  ([absfile|/nix/store/h-a/lib/libc.so|], Right (ElfObject x64 ["libd.so"] "/nix/store/h-a/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-a/lib/libd.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles =
              Set.fromList
                [ [absfile|/nix/store/h-a/lib/liba.so|],
                  [absfile|/nix/store/h-a/lib/libc.so|],
                  [absfile|/nix/store/h-a/lib/libd.so|],
                  [absfile|/nix/store/h-x/data|],
                  [absfile|/nix/store/h-x/broken|]
                ],
            loadedSystemLibraries = Set.empty,
            loadedProblems =
              [ LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libmissing.so" "/nix/store/h-a/lib:",
                LoadProblemNotLoadable [absfile|/nix/store/h-x/data|],
                LoadProblemUnreadable [absfile|/nix/store/h-x/broken|] (ElfReadErrorDynamicSection "truncated")
              ]
          }

    it "searches the directories of the program interpreters the runtime closure names last, for a library traced alone, which some program loads" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], [absfile|/nix/store/h-glibc/lib/ld-linux.so.2|]),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], [absfile|/nix/store/h-glibc/lib/libc.so.6|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 [] "" "" Nothing (Just "/nix/store/h-glibc/lib/ld-linux.so.2"))),
                  ([absfile|/nix/store/h-glibc/lib/libm.so.6|], Right (ElfObject x64 ["libc.so.6", "ld-linux.so.2"] "" "" (Just "libm.so.6") Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], Right (ElfObject x64 [] "" "" (Just "ld-linux.so.2") Nothing)),
                  ([absfile|/nix/store/h-glibc/lib/libc.so.6|], Right (ElfObject x64 ["ld-linux.so.2"] "" "" (Just "libc.so.6") Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-glibc/lib/libm.so.6|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc/lib/ld-linux.so.2|], [absfile|/nix/store/h-glibc/lib/libc.so.6|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "searches the directory of a program's own interpreter, not of every one, and takes an interpreter path as the file system does" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-glibc-a/lib/ld.so|], [absfile|/nix/store/h-glibc-a/lib/ld.so|]),
                  ([absfile|/nix/store/h-glibc-b/lib/ld.so|], [absfile|/nix/store/h-glibc-b/lib/ld.so|]),
                  ([absfile|/nix/store/h-glibc-b/lib/libonly-b.so|], [absfile|/nix/store/h-glibc-b/lib/libonly-b.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/a|], Right (ElfObject x64 ["libonly-b.so"] "" "" Nothing (Just "/nix/store/h-glibc-a/lib/ld.so"))),
                  ([absfile|/nix/store/h-app/bin/b|], Right (ElfObject x64 [] "" "" Nothing (Just "/nix/store/h-glibc-b/lib/../lib/ld.so"))),
                  ([absfile|/nix/store/h-lib/lib/liblone.so|], Right (ElfObject x64 ["libonly-b.so"] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc-a/lib/ld.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc-b/lib/ld.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-glibc-b/lib/libonly-b.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/a|], [absfile|/nix/store/h-lib/lib/liblone.so|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-glibc-a/lib/ld.so|], [absfile|/nix/store/h-glibc-b/lib/libonly-b.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemNotFound [absfile|/nix/store/h-app/bin/a|] "libonly-b.so" "::/nix/store/h-glibc-a/lib"]
          }

    it "takes a library already loaded to be what is needed by the name it was loaded by, though it has no soname" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/a/libnos.so|], [absfile|/a/libnos.so|]),
                  ([absfile|/a/libb.so|], [absfile|/a/libb.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libnos.so", "libb.so"] "/a" "" Nothing Nothing)),
                  ([absfile|/a/libnos.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/a/libb.so|], Right (ElfObject x64 ["libnos.so"] "/b" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/a/libnos.so|], [absfile|/a/libb.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "takes $ORIGIN of a library to be the directory it was found in, not that of the file a link there leads to" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-env/lib/libfoo.so|], [absfile|/nix/store/h-foo/lib/libfoo.so|]),
                  ([absfile|/nix/store/h-env/lib/libbar.so|], [absfile|/nix/store/h-bar/lib/libbar.so|]),
                  ([absfile|/nix/store/h-foo/lib/libfoo.so|], [absfile|/nix/store/h-foo/lib/libfoo.so|]),
                  ([absfile|/nix/store/h-bar/lib/libbar.so|], [absfile|/nix/store/h-bar/lib/libbar.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libfoo.so"] "/nix/store/h-env/lib" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-foo/lib/libfoo.so|], Right (ElfObject x64 ["libbar.so"] "$ORIGIN" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-bar/lib/libbar.so|], Right (ElfObject x64 [] "" "" Nothing Nothing))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-foo/lib/libfoo.so|], [absfile|/nix/store/h-bar/lib/libbar.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = []
          }

    it "passes over a library of the name needed that is built for another class or machine than what it loads into, and searches on" $
      let x86 = x64 {elfTargetClass = ElfClass32}
          arm = x64 {elfTargetMachine = ElfMachine "AArch64"}
       in traceLoads
            LoaderInputs
              { loaderInputsFiles =
                  Map.fromList
                    [ ([absfile|/nix/store/h-z32/lib/libz.so.1|], [absfile|/nix/store/h-z32/lib/libz.so.1|]),
                      ([absfile|/nix/store/h-zarm/lib/libz.so.1|], [absfile|/nix/store/h-zarm/lib/libz.so.1|]),
                      ([absfile|/nix/store/h-z/lib/libz.so.1|], [absfile|/nix/store/h-z/lib/libz.so.1|])
                    ],
                loaderInputsObjects =
                  Map.fromList
                    [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libz.so.1"] "/nix/store/h-z32/lib:/nix/store/h-zarm/lib:/nix/store/h-z/lib" "" Nothing Nothing)),
                      ([absfile|/nix/store/h-z32/lib/libz.so.1|], Right (ElfObject x86 [] "" "" (Just "libz.so.1") Nothing)),
                      ([absfile|/nix/store/h-zarm/lib/libz.so.1|], Right (ElfObject arm [] "" "" (Just "libz.so.1") Nothing)),
                      ([absfile|/nix/store/h-z/lib/libz.so.1|], Right (ElfObject x64 [] "" "" (Just "libz.so.1") Nothing))
                    ],
                loaderInputsSystemLibraries = Set.empty
              }
            [[absfile|/nix/store/h-app/bin/app|]]
            `shouldBe` Loaded
              { loadedFiles = Set.singleton [absfile|/nix/store/h-z/lib/libz.so.1|],
                loadedSystemLibraries = Set.empty,
                loadedProblems = []
              }

    it "traces the program interpreter and a library it finds through links as the files the links lead to, and says it cannot read that library" $
      traceLoads
        LoaderInputs
          { loaderInputsFiles =
              Map.fromList
                [ ([absfile|/nix/store/h-env/lib/ld.so|], [absfile|/nix/store/h-ld/lib/ld.so|]),
                  ([absfile|/nix/store/h-env/lib/libbad.so|], [absfile|/nix/store/h-bad/lib/libbad.so|]),
                  ([absfile|/nix/store/h-ld/lib/ld.so|], [absfile|/nix/store/h-ld/lib/ld.so|]),
                  ([absfile|/nix/store/h-bad/lib/libbad.so|], [absfile|/nix/store/h-bad/lib/libbad.so|])
                ],
            loaderInputsObjects =
              Map.fromList
                [ ([absfile|/nix/store/h-app/bin/app|], Right (ElfObject x64 ["libbad.so"] "/nix/store/h-env/lib" "" Nothing (Just "/nix/store/h-env/lib/ld.so"))),
                  ([absfile|/nix/store/h-ld/lib/ld.so|], Right (ElfObject x64 [] "" "" Nothing Nothing)),
                  ([absfile|/nix/store/h-bad/lib/libbad.so|], Left (ElfReadErrorDynamicSection "truncated"))
                ],
            loaderInputsSystemLibraries = Set.empty
          }
        [[absfile|/nix/store/h-app/bin/app|]]
        `shouldBe` Loaded
          { loadedFiles = Set.fromList [[absfile|/nix/store/h-ld/lib/ld.so|], [absfile|/nix/store/h-bad/lib/libbad.so|]],
            loadedSystemLibraries = Set.empty,
            loadedProblems = [LoadProblemUnreadable [absfile|/nix/store/h-bad/lib/libbad.so|] (ElfReadErrorDynamicSection "truncated")]
          }

  describe "renderLoadProblem" $
    it "says what the dynamic loader cannot load, and where it looked" $
      map
        renderLoadProblem
        [ LoadProblemUnreadable [absfile|/nix/store/h-app/bin/app|] (ElfReadErrorDynamicSection "no dynamic section"),
          LoadProblemUnreadable [absfile|/nix/store/h-app/bin/app|] (ElfReadErrorProgramHeaders "no program headers"),
          LoadProblemNotLoadable [absfile|/nix/store/h-app/bin/app|],
          LoadProblemNotFound [absfile|/nix/store/h-app/bin/app|] "libGL.so.1" "/nix/store/h-a/lib:",
          LoadProblemInterpreterNotFound [absfile|/nix/store/h-app/bin/app|] "/lib64/ld-linux-x86-64.so.2"
        ]
        `shouldBe` [ "readelf could not read /nix/store/h-app/bin/app so what it makes the dynamic loader load cannot be found: no dynamic section",
                     "readelf could not read /nix/store/h-app/bin/app so what it makes the dynamic loader load cannot be found: no program headers",
                     "/nix/store/h-app/bin/app is loaded, but is not an ELF file of the runtime closure that the dynamic loader can load.",
                     "/nix/store/h-app/bin/app needs libGL.so.1, which is in none of: /nix/store/h-a/lib:. If the system it runs on provides it, say why in systemLibraries.\"libGL.so.1\".",
                     "/nix/store/h-app/bin/app has the program interpreter /lib64/ld-linux-x86-64.so.2, which is not a file of the runtime closure. If the system it runs on provides it, say why in systemLibraries.\"ld-linux-x86-64.so.2\"."
                   ]
