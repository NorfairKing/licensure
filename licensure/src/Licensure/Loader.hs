{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the dynamic loader loads into a program, found as it searches: an
-- object already loaded by its soname or by the name it was loaded by, as
-- glibc's _dl_name_match_p matches, then the DT_RPATH of an object without
-- a DT_RUNPATH and of those that loaded it, then its DT_RUNPATH, then the
-- directory of the program interpreter, or of every one the runtime closure
-- names for a library traced alone.
-- Each program is traced alone, as the loader loads each into a process of
-- its own.
-- A needed library found nowhere must be one the target system provides;
-- otherwise it is a problem, and in what nixpkgs builds, a bug.
module Licensure.Loader
  ( ElfObject (..),
    ElfTarget (..),
    ElfClass (..),
    parseElfClass,
    renderElfClass,
    ElfMachine (..),
    ElfReadError (..),
    LoaderInputs (..),
    Loaded (..),
    LoadProblem (..),
    renderLoadProblem,
    traceLoads,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Path

-- | What the dynamic loader reads of an ELF file, with its search paths as
-- they are written, which can name $ORIGIN and directories that do not exist.
data ElfObject = ElfObject
  { elfObjectTarget :: !ElfTarget,
    elfObjectNeeded :: ![Text],
    elfObjectRunpath :: !Text,
    elfObjectRpath :: !Text,
    elfObjectSoname :: !(Maybe Text),
    elfObjectInterpreter :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity ElfObject

-- | What an ELF file is built for, as readelf names it.
-- The loader passes over a library built for other than what it loads into,
-- such as a 32-bit one in a directory searched before a 64-bit one, and
-- searches on.
data ElfTarget = ElfTarget
  { elfTargetClass :: !ElfClass,
    elfTargetMachine :: !ElfMachine
  }
  deriving (Show, Eq, Generic)

instance Validity ElfTarget

-- | Whether an ELF file is 32-bit or 64-bit.
data ElfClass
  = ElfClass32
  | ElfClass64
  | -- | Neither, as readelf writes it, such as none for a file that says no
    -- class, which still differs from both and from other such files.
    ElfClassOther !Text
  deriving (Show, Eq, Generic)

-- [allow:HsValidateExtendsGeneric] Its one field is a Text, which nothing
-- outside the text library can make invalid.
-- So genericValidate would check nothing that a test, or a mutant, could tell
-- apart.
instance Validity ElfClass where
  validate elfClass =
    declare "It is what readelf writes of it" $ parseElfClass (renderElfClass elfClass) == elfClass

-- | The class of an ELF file, from what readelf writes of it.
parseElfClass :: Text -> ElfClass
parseElfClass = \case
  "ELF32" -> ElfClass32
  "ELF64" -> ElfClass64
  other -> ElfClassOther other

-- | The class of an ELF file, as readelf writes it.
renderElfClass :: ElfClass -> Text
renderElfClass = \case
  ElfClass32 -> "ELF32"
  ElfClass64 -> "ELF64"
  ElfClassOther other -> other

-- | The machine an ELF file is built for, as readelf names it.
-- The loader only tells machines apart, and readelf knows hundreds, so it is
-- kept as named rather than parsed.
newtype ElfMachine = ElfMachine {unElfMachine :: Text}
  deriving (Show, Eq, Generic)

instance Validity ElfMachine

-- | Why what the dynamic loader reads of an ELF file could not be read.
data ElfReadError
  = -- | What readelf said, failing on its dynamic section.
    ElfReadErrorDynamicSection !Text
  | -- | What readelf said, failing on its file header or program headers.
    ElfReadErrorProgramHeaders !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity ElfReadError

-- | What the dynamic loader can find, in the runtime closure.
data LoaderInputs = LoaderInputs
  { -- | Every path to a file of the runtime closure, as reached through
    -- symbolic links too, with the file it is.
    loaderInputsFiles :: !(Map (Path Abs File) (Path Abs File)),
    -- | What the dynamic loader reads of each ELF file of the runtime closure
    -- that it can load, by the file it is, or why that could not be read.
    loaderInputsObjects :: !(Map (Path Abs File) (Either ElfReadError ElfObject)),
    -- | The libraries that the system it runs on provides, by soname.
    loaderInputsSystemLibraries :: !(Set Text)
  }

-- | What the dynamic loader loads into what it is given.
data Loaded = Loaded
  { loadedFiles :: !(Set (Path Abs File)),
    loadedSystemLibraries :: !(Set Text),
    loadedProblems :: ![LoadProblem]
  }
  deriving (Show, Eq)

data LoadProblem
  = LoadProblemUnreadable !(Path Abs File) !ElfReadError
  | LoadProblemNotLoadable !(Path Abs File)
  | -- | What has which program interpreter, which is not a file of the runtime
    -- closure.
    LoadProblemInterpreterNotFound !(Path Abs File) !Text
  | -- | What needs what, and where the loader looked for it.
    LoadProblemNotFound !(Path Abs File) !Text !Text
  deriving (Show, Eq, Ord)

renderLoadProblem :: LoadProblem -> String
renderLoadProblem = \case
  LoadProblemUnreadable file err ->
    unwords
      [ "readelf could not read",
        toFilePath file,
        "so what it makes the dynamic loader load cannot be found:",
        Text.unpack $ case err of
          ElfReadErrorDynamicSection message -> message
          ElfReadErrorProgramHeaders message -> message
      ]
  LoadProblemInterpreterNotFound file interpreter -> unwords [concat [toFilePath file, " has the program interpreter ", Text.unpack interpreter, ", which is not a file of the runtime closure."], concat ["If the system it runs on provides it, say why in systemLibraries.\"", Text.unpack (fileNameOf interpreter), "\"."]]
  LoadProblemNotLoadable file -> unwords [toFilePath file, "is loaded, but is not an ELF file of the runtime closure that the dynamic loader can load."]
  LoadProblemNotFound file needed search -> unwords [concat [toFilePath file, " needs ", Text.unpack needed, ", which is in none of: ", Text.unpack search, "."], concat ["If the system it runs on provides it, say why in systemLibraries.\"", Text.unpack needed, "\"."]]

-- | A file to trace, with the DT_RPATH it inherits from what loaded it and the
-- default directories to search last: those of the program interpreter.
data Pending = Pending
  { -- | Where it was found, whose directory is its $ORIGIN, as glibc takes
    -- the origin of a library from the path it opened rather than from the
    -- file a link there leads to.
    pendingPath :: !(Path Abs File),
    pendingFile :: !(Path Abs File),
    pendingInherited :: !Text,
    pendingDefaults :: !Text
  }

data TraceState = TraceState
  { traceStateSeen :: !(Set (Path Abs File)),
    -- | What is loaded, by each name it can be found by: its soname, and
    -- the name it was loaded by, which a library without a soname, such as
    -- a Rust cdylib, is found by alone.
    traceStateNames :: !(Map Text (Path Abs File)),
    traceStateFiles :: !(Set (Path Abs File)),
    traceStateSystemLibraries :: !(Set Text),
    -- | In the order they were found.
    traceStateProblems :: !(Seq LoadProblem)
  }

-- | What the dynamic loader loads into the programs and libraries given, as
-- the files they are.
traceLoads :: LoaderInputs -> [Path Abs File] -> Loaded
traceLoads inputs roots =
  let interpreterDirs =
        Text.intercalate
          ":"
          ( Set.toList
              ( Set.fromList
                  [ directoryOf interpreter
                  | Right object <- Map.elems (loaderInputsObjects inputs),
                    Just interpreter <- [elfObjectInterpreter object],
                    Just _ <- [parseAbsFile (Text.unpack (withoutDotDots interpreter)) >>= (`Map.lookup` loaderInputsFiles inputs)]
                  ]
              )
          )
      traced = [traceRoot inputs interpreterDirs root | root <- Set.toList (Set.fromList roots)]
   in Loaded
        { loadedFiles = Set.unions (map loadedFiles traced),
          loadedSystemLibraries = Set.unions (map loadedSystemLibraries traced),
          loadedProblems = nubOrd (concatMap loadedProblems traced)
        }

-- | What the loader loads into a program or library alone.
-- Where it has no program interpreter in the runtime closure, it searches last
-- the directories given: those of every program interpreter the runtime
-- closure holds.
traceRoot :: LoaderInputs -> Text -> Path Abs File -> Loaded
traceRoot inputs interpreterDirs root =
  let start =
        TraceState
          { traceStateSeen = Set.empty,
            traceStateNames = Map.empty,
            traceStateFiles = Set.empty,
            traceStateSystemLibraries = Set.empty,
            traceStateProblems = Seq.empty
          }
      traced = drain inputs (Seq.singleton (Pending root root "" interpreterDirs)) start
   in Loaded
        { loadedFiles = traceStateFiles traced,
          loadedSystemLibraries = traceStateSystemLibraries traced,
          loadedProblems = toList (traceStateProblems traced)
        }

withProblem :: LoadProblem -> TraceState -> TraceState
withProblem problem state = state {traceStateProblems = traceStateProblems state Seq.|> problem}

-- | Traces every file pending, and what each loads in turn, breadth first, as
-- the loader does.
drain :: LoaderInputs -> Seq Pending -> TraceState -> TraceState
drain inputs pending state = case Seq.viewl pending of
  Seq.EmptyL -> state
  current Seq.:< rest
    | Set.member (pendingFile current) (traceStateSeen state) -> drain inputs rest state
    | otherwise ->
        let file = pendingFile current
            seenState = state {traceStateSeen = Set.insert file (traceStateSeen state)}
         in case Map.lookup file (loaderInputsObjects inputs) of
              Nothing -> drain inputs rest (withProblem (LoadProblemNotLoadable file) seenState)
              Just (Left err) -> drain inputs rest (withProblem (LoadProblemUnreadable file err) seenState)
              Just (Right object) ->
                let (newPending, newState) = traceObject inputs current object seenState
                 in drain inputs (rest Seq.>< newPending) newState

-- | What an object makes the loader load, searched for one needed library
-- after the other, so that a library loaded for an earlier one is found by
-- its names for a later one, but not the other way around.
-- The loader reads the soname of a library as it maps it, before it loads
-- what that needs in turn.
traceObject :: LoaderInputs -> Pending -> ElfObject -> TraceState -> (Seq Pending, TraceState)
traceObject inputs current object state =
  let file = pendingFile current
      -- What a path leads to, as the path it is and the file it is.
      resolve :: Text -> Maybe (Path Abs File, Path Abs File)
      resolve path = do
        reached <- parseAbsFile (Text.unpack (withoutDotDots path))
        resolved <- Map.lookup reached (loaderInputsFiles inputs)
        pure (reached, resolved)
      loadable :: Text -> Maybe (Path Abs File, Path Abs File)
      -- What a search finds at a path: an ELF file built for what the object
      -- loads into, or one licensure cannot read, which it then reports.
      loadable path =
        resolve path >>= \(reached, resolved) -> case Map.lookup resolved (loaderInputsObjects inputs) of
          Nothing -> Nothing
          Just (Left _) -> Just (reached, resolved)
          Just (Right found)
            | elfObjectTarget found == elfObjectTarget object -> Just (reached, resolved)
            | otherwise -> Nothing
      interpreter = (\path -> (path, resolve path)) <$> elfObjectInterpreter object
      defaults = case interpreter of
        Just (path, Just _) -> directoryOf path
        _ -> pendingDefaults current
      origin = Text.dropWhileEnd (== '/') (Text.pack (toFilePath (parent (pendingPath current))))
      withOrigin :: Text -> Text
      withOrigin = Text.replace "$ORIGIN" origin . Text.replace "${ORIGIN}" origin
      runpath = withOrigin (elfObjectRunpath object)
      rpath = withOrigin (elfObjectRpath object)
      (search, passed) =
        if Text.null runpath
          then (Text.intercalate ":" [rpath, pendingInherited current, defaults], Text.intercalate ":" [rpath, pendingInherited current])
          else (Text.intercalate ":" [runpath, defaults], pendingInherited current)
      find :: Map Text (Path Abs File) -> Text -> Maybe (Path Abs File, Path Abs File)
      find names needed
        | "/" `Text.isInfixOf` needed = resolve needed
        | otherwise =
            ((\loaded -> (loaded, loaded)) <$> Map.lookup needed names)
              <|> foldr (\dir later -> loadable (Text.intercalate "/" [dir, needed]) <|> later) Nothing (Text.splitOn ":" search)
      missing :: Text -> LoadProblem -> TraceState -> TraceState
      missing name problem =
        if Set.member name (loaderInputsSystemLibraries inputs)
          then \traced -> traced {traceStateSystemLibraries = Set.insert name (traceStateSystemLibraries traced)}
          else withProblem problem
      withFound :: Text -> Path Abs File -> TraceState -> TraceState
      withFound name resolved traced =
        let names = Map.insert name resolved $ case Map.lookup resolved (loaderInputsObjects inputs) of
              Just (Right found) -> maybe id (`Map.insert` resolved) (elfObjectSoname found) (traceStateNames traced)
              _ -> traceStateNames traced
         in traced
              { traceStateNames = names,
                traceStateFiles = Set.insert resolved (traceStateFiles traced)
              }
      withSoname :: TraceState -> TraceState
      withSoname traced = traced {traceStateNames = maybe id (`Map.insert` file) (elfObjectSoname object) (traceStateNames traced)}
      (interpreterPending, interpreted) = case interpreter of
        Nothing -> (Seq.empty, withSoname state)
        Just (path, Just (reached, resolved)) -> (Seq.singleton (Pending reached resolved "" defaults), withFound path resolved (withSoname state))
        Just (path, Nothing) -> (Seq.empty, missing (fileNameOf path) (LoadProblemInterpreterNotFound file path) (withSoname state))
      step :: (Seq Pending, TraceState) -> Text -> (Seq Pending, TraceState)
      step (found, traced) needed = case find (traceStateNames traced) needed of
        Just (reached, resolved) -> (found Seq.|> Pending reached resolved passed defaults, withFound needed resolved traced)
        Nothing -> (found, missing needed (LoadProblemNotFound file needed search) traced)
   in foldl' step (interpreterPending, interpreted) (elfObjectNeeded object)

-- | The directory a path names a file in, as it is written.
directoryOf :: Text -> Text
directoryOf = Text.dropEnd 1 . fst . Text.breakOnEnd "/"

-- | The name of the file a path names, as it is written.
fileNameOf :: Text -> Text
fileNameOf = snd . Text.breakOnEnd "/"

-- | A path with each directory followed by .. left out, as the file system
-- takes it where no directory on the way is a symbolic link, and without the
-- empty and . parts that writing it can leave.
withoutDotDots :: Text -> Text
withoutDotDots path =
  let collapse :: [Text] -> Text -> [Text]
      collapse kept = \case
        ".." -> drop 1 kept
        "." -> kept
        "" -> kept
        part -> part : kept
   in Text.concat ["/", Text.intercalate "/" (reverse (foldl' collapse [] (Text.splitOn "/" path)))]
