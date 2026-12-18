{-# LANGUAGE OverloadedStrings #-}

-- | GHC's boot libraries laid out as licensure reads them: GHC's package
-- database, the source of each boot library where its cabal file is, and the
-- record of how GHC's build changes that source, which is the part of GHC's
-- own records about the files under it, without the names of the patches,
-- because which of them change which library is not known.
module Licensure.Records.Boot
  ( fromCabalTemplate,
    confUnitName,
    bootRecord,
    isLicenseFileName,
  )
where

import qualified Data.ByteString as SB
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Records

-- | A cabal file from the template GHC's build fills in for the libraries it
-- ships, with the versions, name suffix and source root it leaves to that,
-- for which licensure takes the versions from the package database.
fromCabalTemplate :: Text -> Text
fromCabalTemplate =
  let withoutProjectVersions :: Text -> Text
      withoutProjectVersions template = case Text.breakOn "@ProjectVersion" template of
        (before, rest)
          | Text.null rest -> before
          | otherwise ->
              let afterName = Text.dropWhile (\c -> isAsciiUpper c || isAsciiLower c) (Text.drop (Text.length "@ProjectVersion") rest)
               in case Text.stripPrefix "@" afterName of
                    Just afterVariable -> Text.concat [before, "0", withoutProjectVersions afterVariable]
                    Nothing -> Text.concat [before, "@ProjectVersion", withoutProjectVersions (Text.drop (Text.length "@ProjectVersion") rest)]
   in Text.replace "@SourceRoot@" "." . Text.replace "@Suffix@" "" . withoutProjectVersions

-- | The name of the unit a file of GHC's package database is about, by its
-- name field, if it has one.
confUnitName :: Text -> Maybe Text
confUnitName conf =
  case [Text.strip rest | line <- Text.lines conf, Just rest <- [Text.stripPrefix "name:" line]] of
    name : _ | not (Text.null name) -> Just name
    _ -> Nothing

-- | The record of how GHC's build changes the source of a boot library, given
-- the directory of its cabal file inside GHC's source, . for the top of it,
-- and GHC's records, each with its diffs, with each file of GHC's source by
-- its path inside the library's source, as everything else about the library
-- names it.
bootRecord :: Text -> [(Record, [SB.ByteString])] -> (Record, [SB.ByteString])
bootRecord dir records =
  let inside :: Text -> Maybe Text
      inside file
        -- GHC's records of what it edits after its build name what it
        -- installs by the output that holds it, as $out, which is not in its
        -- source.
        | "$" `Text.isPrefixOf` file = Nothing
        | dir == "." = Just file
        | otherwise = Text.stripPrefix (Text.concat [dir, "/"]) file
      entries = [(path, diff) | (record, diffs) <- records, (file, diff) <- zip (recordFiles record) diffs, Just path <- [inside file]]
   in ( Record
          { recordPatches = Nothing,
            recordFiles = map fst entries,
            recordEditedFiles = Nothing
          },
        map snd entries
      )

-- | Whether a file at the top of a source is a license file, by its name, as
-- licen[cs]e* or copying* in any case.
isLicenseFileName :: Text -> Bool
isLicenseFileName name =
  let lower = Text.toLower name
   in any (`Text.isPrefixOf` lower) ["licence", "license", "copying"]
