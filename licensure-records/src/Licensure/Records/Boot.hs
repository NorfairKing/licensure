{-# LANGUAGE OverloadedStrings #-}

-- | GHC's boot libraries laid out for licensure: GHC's package database,
-- the source of each boot library (the directory of its cabal file), and a
-- record of how GHC's build changes that source.
-- The record is the part of GHC's own records about files in that directory.
-- It has no patch names, because it is not known which patch changes which
-- library.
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

-- | Fills in a cabal file template from GHC's build.
-- GHC's version variables become 0, the name suffix becomes empty, and the
-- source root becomes the cabal file's directory.
-- The versions do not matter, because licensure takes them from the package
-- database.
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

-- | The record of how GHC's build changes the source of one boot library.
-- Takes the directory of the library's cabal file inside GHC's source
-- ("." for the top) and GHC's records with their diffs.
-- Keeps only files under that directory, named by their path inside it.
bootRecord :: Text -> [(Record, [SB.ByteString])] -> (Record, [SB.ByteString])
bootRecord dir records =
  let inside :: Text -> Maybe Text
      inside file
        -- Records of edits after the build name installed files by their
        -- output, such as $out/bin/ghc.
        -- Those are not in the source.
        | "$" `Text.isPrefixOf` file = Nothing
        | dir == "." = Just file
        | otherwise = Text.stripPrefix (Text.concat [dir, "/"]) file
      entries = [(file {changedFilePath = path}, diff) | (record, diffs) <- records, (file, diff) <- zip (recordFiles record) diffs, Just path <- [inside (changedFilePath file)]]
   in ( Record
          { recordPatches = Nothing,
            recordFiles = map fst entries,
            recordEditedFiles = Nothing,
            recordSourceSubdir = Nothing
          },
        map snd entries
      )

-- | Whether a file at the top of a source is a license file, by its name, as
-- licen[cs]e* or copying* in any case.
isLicenseFileName :: Text -> Bool
isLicenseFileName name =
  let lower = Text.toLower name
   in any (`Text.isPrefixOf` lower) ["licence", "license", "copying"]
