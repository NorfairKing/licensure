{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the dynamic loader loads into a program, found as it searches: an
-- object already loaded by its soname, then the DT_RPATH of an object without
-- a DT_RUNPATH and of those that loaded it, then its DT_RUNPATH, then the
-- directory of the program interpreter.
-- Where it would find nothing, a library of that file name anywhere in the
-- runtime closure is taken to be what it loads, and every one of them where
-- several share it, because whatever loads a plugin can find its libraries
-- for it, or else a library the system it runs on provides.
module Licensure.Loader
  ( ElfObject (..),
    ElfReadError (..),
    LoaderInputs (..),
    Loaded (..),
    LoadProblem (..),
    renderLoadProblem,
    traceLoads,
  )
where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Path

-- | What the dynamic loader reads of an ELF file, with its search paths as
-- they are written, which can name $ORIGIN and directories that do not exist.
data ElfObject = ElfObject
  { elfObjectNeeded :: ![Text],
    elfObjectRunpath :: !Text,
    elfObjectRpath :: !Text,
    elfObjectSoname :: !(Maybe Text),
    elfObjectInterpreter :: !(Maybe Text)
  }

-- | Why what the dynamic loader reads of an ELF file could not be read.
data ElfReadError
  = -- | What readelf said, failing on its dynamic section.
    ElfReadErrorDynamicSection !Text
  | -- | What readelf said, failing on its program headers.
    ElfReadErrorProgramHeaders !Text
  deriving (Show, Eq)

-- | What the dynamic loader can find, in the runtime closure.
data LoaderInputs = LoaderInputs
  { -- | Every path to a file of the runtime closure, as reached through
    -- symbolic links too, with the file it is.
    loaderInputsFiles :: !(Map (Path Abs File) (Path Abs File)),
    -- | What the dynamic loader reads of each ELF file of the runtime closure
    -- that it can load, by the file it is, or why that could not be read.
    loaderInputsObjects :: !(Map (Path Abs File) (Either ElfReadError ElfObject)),
    -- | The shared libraries of the runtime closure, by their file name.
    loaderInputsLibraries :: !(Map Text [Path Abs File]),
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
  | -- | What needs what, and where the loader looked for it.
    LoadProblemNotFound !(Path Abs File) !Text !Text
  deriving (Show, Eq)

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
  LoadProblemNotLoadable file -> unwords [toFilePath file, "is loaded, but is no ELF file of the runtime closure that the dynamic loader can load."]
  LoadProblemNotFound file needed search -> unwords [concat [toFilePath file, " needs ", Text.unpack needed, ", which is in none of: ", Text.unpack search, "."], concat ["If the system it runs on provides it, say why in systemLibraries.\"", Text.unpack needed, "\"."]]

-- | A file to trace, with the DT_RPATH it inherits from what loaded it and the
-- directory of the program interpreter.
data Pending = Pending
  { pendingFile :: !(Path Abs File),
    pendingInherited :: !Text,
    pendingDefaults :: !Text
  }

data Unresolved = Unresolved
  { unresolvedFile :: !(Path Abs File),
    unresolvedNeeded :: !Text,
    unresolvedSearch :: !Text,
    unresolvedDefaults :: !Text
  }

data TraceState = TraceState
  { traceStateSeen :: !(Set (Path Abs File)),
    traceStateSonames :: !(Map Text (Path Abs File)),
    traceStateLoaded :: !Loaded
  }

-- | What the dynamic loader loads into the programs and libraries given, as
-- the files they are.
traceLoads :: LoaderInputs -> [Path Abs File] -> Loaded
traceLoads inputs roots =
  let start =
        TraceState
          { traceStateSeen = Set.empty,
            traceStateSonames = Map.empty,
            traceStateLoaded = Loaded Set.empty Set.empty []
          }
   in traceStateLoaded (rounds inputs [Pending root "" "" | root <- roots] start)

-- | Traces what is pending, and then where what it needs is not found, as the
-- loader falls back, what that brings in, until nothing more is.
rounds :: LoaderInputs -> [Pending] -> TraceState -> TraceState
rounds inputs pending state = case pending of
  [] -> state
  _ : _ ->
    let (unresolved, traced) = drain inputs pending [] state
        (next, fallenBack) = foldl' (fallBack inputs) ([], traced) unresolved
     in rounds inputs next fallenBack

withLoaded :: (Loaded -> Loaded) -> TraceState -> TraceState
withLoaded change state = state {traceStateLoaded = change (traceStateLoaded state)}

fallBack :: LoaderInputs -> ([Pending], TraceState) -> Unresolved -> ([Pending], TraceState)
fallBack inputs (next, state) entry =
  let needed = unresolvedNeeded entry
   in if Map.member needed (traceStateSonames state)
        then (next, state)
        else case Map.lookup needed (loaderInputsLibraries inputs) of
          Just candidates ->
            ( next ++ [Pending candidate "" (unresolvedDefaults entry) | candidate <- candidates],
              withLoaded (\loaded -> loaded {loadedFiles = Set.union (Set.fromList candidates) (loadedFiles loaded)}) state
            )
          Nothing
            | Set.member needed (loaderInputsSystemLibraries inputs) ->
                (next, withLoaded (\loaded -> loaded {loadedSystemLibraries = Set.insert needed (loadedSystemLibraries loaded)}) state)
            | otherwise ->
                (next, withLoaded (\loaded -> loaded {loadedProblems = loadedProblems loaded ++ [LoadProblemNotFound (unresolvedFile entry) needed (unresolvedSearch entry)]}) state)

-- | Traces every file pending, and what each loads in turn, collecting what
-- the search finds nowhere.
drain :: LoaderInputs -> [Pending] -> [Unresolved] -> TraceState -> ([Unresolved], TraceState)
drain inputs pending unresolved state = case pending of
  [] -> (unresolved, state)
  current : rest
    | Set.member (pendingFile current) (traceStateSeen state) -> drain inputs rest unresolved state
    | otherwise ->
        let file = pendingFile current
            seenState = state {traceStateSeen = Set.insert file (traceStateSeen state)}
            withProblem :: LoadProblem -> TraceState
            withProblem problem = withLoaded (\loaded -> loaded {loadedProblems = loadedProblems loaded ++ [problem]}) seenState
         in case Map.lookup file (loaderInputsObjects inputs) of
              Nothing -> drain inputs rest unresolved (withProblem (LoadProblemNotLoadable file))
              Just (Left err) -> drain inputs rest unresolved (withProblem (LoadProblemUnreadable file err))
              Just (Right object) ->
                let (newPending, newUnresolved, newState) = traceObject inputs current object seenState
                 in drain inputs (rest ++ newPending) (unresolved ++ newUnresolved) newState

traceObject :: LoaderInputs -> Pending -> ElfObject -> TraceState -> ([Pending], [Unresolved], TraceState)
traceObject inputs current object state =
  let file = pendingFile current
      resolve :: Text -> Maybe (Path Abs File)
      resolve path = parseAbsFile (Text.unpack (withoutDotDots path)) >>= (`Map.lookup` loaderInputsFiles inputs)
      interpreter = elfObjectInterpreter object >>= \path -> (,) path <$> resolve path
      defaults = maybe (pendingDefaults current) (directoryOf . fst) interpreter
      origin = Text.dropWhileEnd (== '/') (Text.pack (toFilePath (parent file)))
      withOrigin :: Text -> Text
      withOrigin = Text.replace "$ORIGIN" origin . Text.replace "${ORIGIN}" origin
      runpath = withOrigin (elfObjectRunpath object)
      rpath = withOrigin (elfObjectRpath object)
      (search, passed) =
        if Text.null runpath
          then (Text.intercalate ":" [rpath, pendingInherited current, defaults], Text.intercalate ":" [rpath, pendingInherited current])
          else (Text.intercalate ":" [runpath, defaults], pendingInherited current)
      sonames = maybe id (`Map.insert` file) (elfObjectSoname object) (traceStateSonames state)
      find :: Text -> Maybe (Path Abs File)
      find needed
        | "/" `Text.isInfixOf` needed = resolve needed
        | otherwise =
            Map.lookup needed sonames
              <|> foldr (\dir later -> if Text.null dir then later else resolve (Text.intercalate "/" [dir, needed]) <|> later) Nothing (Text.splitOn ":" search)
      results = [(needed, find needed) | needed <- elfObjectNeeded object]
      interpreterPending = [Pending resolved "" defaults | Just (_, resolved) <- [interpreter]]
      foundPending = [Pending resolved passed defaults | (_, Just resolved) <- results]
      newUnresolved = [Unresolved file needed search defaults | (needed, Nothing) <- results]
      found =
        Set.unions
          [ Set.fromList [resolved | Just (_, resolved) <- [interpreter]],
            Set.fromList [resolved | (_, Just resolved) <- results]
          ]
      newState = withLoaded (\loaded -> loaded {loadedFiles = Set.union found (loadedFiles loaded)}) state
   in ( interpreterPending ++ foundPending,
        newUnresolved,
        newState {traceStateSonames = sonames}
      )

-- | The directory a path names a file in, as it is written.
directoryOf :: Text -> Text
directoryOf path = case Text.breakOnEnd "/" path of
  ("", _) -> "."
  ("/", _) -> "/"
  (directory, _) -> Text.dropEnd 1 directory

-- | A path with each directory followed by .. left out, as the file system
-- takes it where no directory on the way is a symbolic link, and without the
-- empty and . parts that writing it can leave.
withoutDotDots :: Text -> Text
withoutDotDots path =
  let collapse :: [Text] -> Text -> [Text]
      collapse kept part = case (part, kept) of
        ("..", _ : rest) -> rest
        ("..", []) -> []
        (".", _) -> kept
        ("", _) -> kept
        _ -> part : kept
   in Text.concat ["/", Text.intercalate "/" (reverse (foldl' collapse [] (Text.splitOn "/" path)))]
