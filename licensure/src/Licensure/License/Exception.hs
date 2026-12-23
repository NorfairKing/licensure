{-# LANGUAGE OverloadedStrings #-}

-- | The exceptions to licenses that licensure knows, each as the licenses its
-- text is an exception to and the clauses it adds to them.
module Licensure.License.Exception
  ( bisonException22,
    gccException20,
    gccException31,
    llvmException,
  )
where

import Licensure.License
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

-- | What is compiled into what is distributed, or loaded into it, as object
-- code alone, which is what the exceptions for compiled code are about: a
-- copy that is also in source form is not.
combinedObjectCode :: Condition
combinedObjectCode = combined .&& objectForm .&& notC sourceForm

-- | The exception for the skeleton of Bison, which lets a larger work that
-- holds it, such as a parser Bison generates, be distributed under any
-- terms, so long as that work is not itself a parser generator that uses
-- the skeleton as one; licensure cannot see that, so it obliges an
-- obligation that the policy states whether we meet.
-- Bison added it to its skeleton under version 2 of the GPL or later, and
-- keeps it under version 3 or later, so it holds under whichever of those
-- versions the skeleton is taken under.
bisonException22 :: Exception
bisonException22 =
  Exception
    { exceptionName = ExceptionNameBison22,
      exceptionLicenses = [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater],
      exceptionClauses =
        [ clause "its special exception" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramNoParserGenerator)),
          clause "its special exception" combined (waives (WaiverAllBut [ObligationOfProgram OfProgramNoParserGenerator]))
        ],
      exceptionWholeGrants = [permitsWholeUnder "its special exception" WholeFormsAny WholeLicensesAny]
    }

-- | The FSF's exception, under version 2 of the GPL or the LGPL, that lets any
-- program link the compiled file it covers and be distributed without any
-- restriction coming from that file.
-- libiberty's demangler in libstdc++, libgit2 and glibc's soft-fp in libgcc
-- carry it.
-- The GPL still covers modifying the file, as the exception says, so the
-- changes to a modified one are still to be stated, and to be under it.
gccException20 :: Exception
gccException20 =
  Exception
    { exceptionName = ExceptionNameGCC20,
      exceptionLicenses = [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameLGPL2Only, LicenseNameLGPL2OrLater, LicenseNameLGPL21Only, LicenseNameLGPL21OrLater],
      exceptionClauses =
        [ clause "its permission to link the compiled file into combinations" combinedObjectCode (waives (WaiverAllBut [ObligationShown ShownChangedFiles, ObligationShown ShownChangesDated, ObligationAttested AttestedChangesLicensed]))
        ],
      exceptionWholeGrants = [permitsWholeUnder "its permission to link the compiled file into combinations" WholeFormsObjectCode WholeLicensesAny]
    }

-- | The exception for the runtime of GCC, under version 3 of the GPL, which
-- lets the Target Code it is compiled into be conveyed under any terms, so
-- long as all of that was compiled by an Eligible Compilation Process,
-- which it obliges as an obligation of its own, so that licensure can tell
-- whether it is met, or ask.
-- It applies only to object code, which Target Code is, whether compiled in
-- or loaded (as libgcc_s and libstdc++ are), and not to a shipped copy of the
-- runtime libraries that nothing distributed loads.
gccException31 :: Exception
gccException31 =
  Exception
    { exceptionName = ExceptionNameGCC31,
      exceptionLicenses = [LicenseNameGPL3Only, LicenseNameGPL3OrLater],
      exceptionClauses =
        [ clause "§1" (conveyed .&& combinedObjectCode) (obliges (ObligationAttested AttestedEligibleCompilation)),
          clause "§1" combinedObjectCode (waives (WaiverAllBut [ObligationAttested AttestedEligibleCompilation]))
        ],
      exceptionWholeGrants = [permitsWholeUnder "§1" WholeFormsObjectCode WholeLicensesAny]
    }

-- | LLVM's exception to Apache 2.0, which licensure takes to add nothing to
-- it.
-- It waives §4(a), §4(b) and §4(d) for the portions of what it covers that
-- compiling one's own source embeds in object code, which licensure cannot
-- tell apart from a compiled-in LLVM library, so licensure waives none of
-- them.
-- A part where only such portions are compiled in can declare in its
-- obligations override that its notice is not owed.
-- It lets what it covers be combined with code under the GPL 2 only where a
-- court finds that Apache 2.0 conflicts with that, which licensure cannot
-- know either, so it permits that only as Apache 2.0 does.
llvmException :: Exception
llvmException =
  Exception
    { exceptionName = ExceptionNameLLVM,
      exceptionLicenses = [LicenseNameApache2],
      exceptionClauses = [],
      exceptionWholeGrants = []
    }
