{-# LANGUAGE OverloadedStrings #-}

-- | The exceptions to licenses that licensure knows, each as the clauses its
-- text adds to the license it is an exception to.
module Licensure.License.Exception
  ( bisonException22,
    gccException20,
    gccException31,
    llvmException,
  )
where

import Licensure.License
import Licensure.LicenseName

-- | The exception for the skeleton of Bison, which lets a larger work that
-- holds it, such as a parser Bison generates, be distributed under any
-- terms.
bisonException22 :: Exception
bisonException22 =
  Exception
    { exceptionName = ExceptionNameBison22,
      exceptionClauses =
        [ clause "its special exception" combined (waives WaiverEvery),
          clause "its special exception" combined (permitsWholeUnder WholeLicensesAny)
        ]
    }

-- | The exception of the FSF that lets any program link the compiled file it
-- covers, and be distributed without any restriction coming from that file,
-- such as libiberty's demangler in libstdc++, libgit2, or glibc's soft-fp in
-- libgcc.
gccException20 :: Exception
gccException20 =
  Exception
    { exceptionName = ExceptionNameGCC20,
      exceptionClauses =
        [ clause "its permission to link the compiled file into combinations" combined (waives WaiverEvery),
          clause "its permission to link the compiled file into combinations" combined (permitsWholeUnder WholeLicensesAny)
        ]
    }

-- | The exception for the runtime of GCC, which lets what it is compiled
-- into be conveyed under any terms.
gccException31 :: Exception
gccException31 =
  Exception
    { exceptionName = ExceptionNameGCC31,
      exceptionClauses =
        [ clause "§1" combined (waives WaiverEvery),
          clause "§1" combined (permitsWholeUnder WholeLicensesAny)
        ]
    }

-- | LLVM's exception to Apache 2.0, which waives what the license asks of
-- the portions of what it covers that compiling embeds in object code, and
-- lets what it covers be combined with code under the GPL 2.
llvmException :: Exception
llvmException =
  Exception
    { exceptionName = ExceptionNameLLVM,
      exceptionClauses =
        [ -- It waives §4(a), §4(b) and §4(d).
          clause "its exception for embedded portions" compiledIn (waives (WaiverOnly [ObligationNotice, ObligationChangesStated])),
          clause "its exception for combining with the GPLv2" combined (permitsWholeUnder (WholeLicensesOnly [LicenseNameGPL2Only, LicenseNameGPL2OrLater]))
        ]
    }
