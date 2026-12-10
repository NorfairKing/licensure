{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a license obliges us to, as a function of how its part is used, of
-- whether it was modified, and of what an audience receives, and whether we
-- can meet that.
module Licensure.Obligation
  ( Obligation (..),
    renderObligation,
    parseObligation,
    Conditions (..),
    Modified (..),
    licenseObligations,
    termsObligations,
    OurWork (..),
    mayBeCombinedUnder,
    combinesInto,
    Unmet (..),
    Declaration (..),
    renderDeclaration,
    unmetBy,
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import GHC.Generics (Generic)
import Licensure
import Licensure.Policy

-- | What a license can oblige us to towards an audience.
data Obligation
  = -- | Show its notice: its copyright and license text.
    ObligationNotice
  | -- | Make its corresponding source available.
    ObligationSource
  | -- | Make what was changed in it known, which its patches, shipped with its
    -- source, do.
    ObligationChangesStated
  | -- | Make it possible to relink what it is compiled into with a modified
    -- version of it.
    ObligationRelinkable
  | -- | Offer the whole of what it is compiled into or loaded into under this
    -- license.
    ObligationCombinedUnder !License
  | -- | Offer its source, and that of what it is part of, to those who use it
    -- over a network.
    ObligationNetworkSource
  | -- | Acknowledge it in advertising that mentions what it does.
    ObligationAdvertisingAcknowledgement
  | -- | Give what is needed to install a modified version of it in the
    -- consumer product it comes in.
    ObligationInstallationInformation
  deriving (Show, Eq, Ord, Generic)

instance Validity Obligation

instance HasCodec Obligation where
  codec = bimapCodec (\name -> maybe (Left (unwords ["Unknown obligation:", Text.unpack name])) Right (parseObligation name)) renderObligation codec

renderObligation :: Obligation -> Text
renderObligation = \case
  ObligationNotice -> "notice"
  ObligationSource -> "source"
  ObligationChangesStated -> "changes-stated"
  ObligationRelinkable -> "relinkable"
  ObligationCombinedUnder license -> Text.concat ["combined-under ", renderLicense license]
  ObligationNetworkSource -> "network-source"
  ObligationAdvertisingAcknowledgement -> "advertising-acknowledgement"
  ObligationInstallationInformation -> "installation-information"

parseObligation :: Text -> Maybe Obligation
parseObligation = \case
  "notice" -> Just ObligationNotice
  "source" -> Just ObligationSource
  "changes-stated" -> Just ObligationChangesStated
  "relinkable" -> Just ObligationRelinkable
  "network-source" -> Just ObligationNetworkSource
  "advertising-acknowledgement" -> Just ObligationAdvertisingAcknowledgement
  "installation-information" -> Just ObligationInstallationInformation
  name -> ObligationCombinedUnder . parseLicense <$> Text.stripPrefix "combined-under " name

-- | Whether a part was changed from what its authors released, such as by the
-- patches nixpkgs applies.
data Modified
  = ModifiedPatched
  | ModifiedUnpatched
  deriving (Show, Eq, Generic)

instance Validity Modified

-- | What a license's obligations are a function of.
data Conditions = Conditions
  { conditionsUse :: !Section,
    conditionsModified :: !Modified,
    conditionsAudience :: !Audience
  }

-- | What a license obliges us to towards one audience, under the conditions
-- its part is used in.
-- An audience that neither receives a part, nor uses it over a network, nor
-- is advertised to, is owed nothing for it.
-- A license licensure does not know is taken to oblige us to everything it
-- could.
licenseObligations :: License -> Conditions -> [Obligation]
licenseObligations license conditions =
  let audience = conditionsAudience conditions
      use = conditionsUse conditions
      received = receives conditions
      -- What is shipped alongside is only handed on, so its license does not
      -- reach what it is shipped with.
      combined = case use of
        SectionStatic -> True
        SectionDynamic -> True
        SectionEmbedded -> True
        SectionShipped -> False
      -- What is compiled in, rather than loaded or handed on.
      compiledIn = case use of
        SectionStatic -> True
        SectionEmbedded -> True
        SectionDynamic -> False
        SectionShipped -> False
      -- What is compiled or loaded into what those who use it over a network
      -- interact with is used by them, and so, licensure takes it, is a
      -- program shipped alongside once it is modified, which can be what they
      -- interact with, where its authors' release is not.
      modified = case conditionsModified conditions of
        ModifiedPatched -> True
        ModifiedUnpatched -> False
      usedOverNetwork = case audienceNetwork audience of
        NetworkInteraction -> combined || modified
        NetworkNone -> False
      advertised = case audienceAdvertising audience of
        AdvertisingDone -> True
        AdvertisingNone -> False
      userProduct = case audienceUserProduct audience of
        UserProductIncluded -> True
        UserProductNone -> False
      when :: Bool -> [Obligation] -> [Obligation]
      when condition obligations = if condition then obligations else []
      nothing :: [Obligation]
      nothing = []
      notice :: [Obligation]
      notice = when received [ObligationNotice]
      -- The advertising clause of the original BSD license and its
      -- descendants binds all advertising that mentions what it covers,
      -- whoever sees it.
      advertisingClause :: [Obligation]
      advertisingClause = notice ++ when advertised [ObligationAdvertisingAcknowledgement]
      apache :: [Obligation]
      apache = when received (ObligationNotice : when modified [ObligationChangesStated])
      copyleftOf :: [Obligation] -> [Obligation]
      copyleftOf combination =
        when received (concat [[ObligationNotice, ObligationSource], when modified [ObligationChangesStated], combination])
      installationInformation :: [Obligation]
      installationInformation = when (received && userProduct) [ObligationInstallationInformation]
      -- The GPL makes the whole of what it is compiled or loaded into its own.
      gpl :: [Obligation]
      gpl = copyleftOf (when combined [ObligationCombinedUnder license])
      gpl3 :: [Obligation]
      gpl3 = gpl ++ installationInformation
      -- The AGPL asks that a version of it modified, which includes one
      -- combined with what is ours, offers its source to those who use it
      -- over a network.
      agpl :: [Obligation]
      agpl = gpl3 ++ when usedOverNetwork (ObligationNetworkSource : when (combined && not received) [ObligationCombinedUnder license])
      -- The LGPL lets what loads it stay as it is, but asks that what it is
      -- compiled into can be relinked with a modified version of it.
      lgpl :: [Obligation]
      lgpl = copyleftOf (when compiledIn [ObligationRelinkable])
      lgpl3 :: [Obligation]
      lgpl3 = lgpl ++ installationInformation
      -- The MPL asks for the source of its own files, and nothing of what they
      -- are compiled into.
      mpl :: [Obligation]
      mpl = when received [ObligationNotice, ObligationSource]
      -- The Artistic Licenses let what they cover be distributed as programs
      -- with where to get its source, which comes along with it here.
      artisticTerms :: [Obligation]
      artisticTerms = when received (concat [[ObligationNotice, ObligationSource], when modified [ObligationChangesStated]])
      -- The EUPL counts giving access to what it covers over a network as
      -- distributing it.
      eupl :: [Obligation]
      eupl = gpl ++ when usedOverNetwork (ObligationNetworkSource : when (combined && not received) [ObligationCombinedUnder license])
      unknown :: [Obligation]
      unknown =
        concat
          [ copyleftOf (concat [when combined [ObligationCombinedUnder license], when compiledIn [ObligationRelinkable]]),
            installationInformation,
            when advertised [ObligationAdvertisingAcknowledgement],
            when usedOverNetwork (ObligationNetworkSource : when (combined && not received) [ObligationCombinedUnder license])
          ]
   in case license of
        License0BSD -> nothing
        LicenseAGPL3Only -> agpl
        LicenseAGPL3OrLater -> agpl
        LicenseApache2 -> apache
        -- LLVM's exception waives what Apache 2.0 asks of the portions of it
        -- that compiling embeds in object code, and nothing else.
        LicenseApache2WithLLVMException -> if compiledIn then nothing else apache
        LicenseBeerware -> notice
        LicenseBrianGladman3Clause -> notice
        LicenseBSD2Clause -> notice
        LicenseBSD3Clause -> notice
        LicenseBSD4Clause -> advertisingClause
        LicenseBSD4ClauseUC -> advertisingClause
        LicenseBSL1 -> nothing
        LicenseBzip2106 -> notice
        LicenseCC0 -> nothing
        LicenseCCBY4 -> notice
        LicenseCurl -> notice
        LicenseGPL2Only -> gpl
        LicenseGPL2OrLater -> gpl
        LicenseGPL3Only -> gpl3
        LicenseGPL3OrLater -> gpl3
        -- The runtime of GCC, which its exception lets compiled programs
        -- carry under any terms, and which licensure takes to cover the
        -- runtime libraries shipped beside them as well.
        LicenseGPL3OrLaterWithGCCException31 -> notice
        -- Code that its exception lets anything link.
        LicenseGPL2OrLaterWithGCCException20 -> notice
        LicenseGPL2OnlyWithGCCException20 -> notice
        LicenseLGPL21OrLaterWithGCCException20 -> notice
        -- The skeleton of Bison, which its exception lets the parsers it
        -- generates carry under any terms.
        LicenseGPL3OrLaterWithBisonException22 -> notice
        -- Permission notices that ask only to be kept.
        LicenseRefHPSGISTL -> notice
        LicenseRefMITSIPB -> notice
        LicenseRefCostelloPunycode -> notice
        LicenseRefRPIRC4 -> notice
        LicenseICU -> notice
        LicenseDtoa -> notice
        LicenseHPNDMarkusKuhn -> nothing
        LicenseISC -> notice
        LicenseLGPL2Only -> lgpl
        LicenseLGPL2OrLater -> lgpl
        LicenseLGPL21Only -> lgpl
        LicenseLGPL21OrLater -> lgpl
        LicenseLGPL3Only -> lgpl3
        LicenseLGPL3OrLater -> lgpl3
        LicenseMIT -> notice
        LicenseMIT0 -> nothing
        LicenseMPL2 -> mpl
        LicenseNCSA -> notice
        LicenseOFL11 -> notice
        LicenseOpenSSL -> advertisingClause
        LicensePostgreSQL -> notice
        LicensePublicDomain -> nothing
        LicenseSunPro -> notice
        LicenseUnicode3 -> notice
        LicenseUnicodeDFS2016 -> notice
        LicenseUnlicense -> nothing
        LicenseWTFPL -> nothing
        LicenseX11 -> notice
        LicenseZlib -> nothing
        LicenseArtistic1 -> artisticTerms
        LicenseArtistic1Perl -> artisticTerms
        LicenseArtistic2 -> artisticTerms
        LicenseBlessing -> nothing
        LicenseBoehmGC -> notice
        LicenseBSD2ClauseViews -> notice
        LicenseBSD43Tahoe -> advertisingClause
        LicenseEUPL12 -> eupl
        LicenseGPL1OrLater -> gpl
        LicenseInfoZIP -> apache
        LicensePython2 -> notice
        LicenseRSAMD -> advertisingClause
        LicenseSleepycat -> gpl
        LicenseSpencer86 -> notice
        LicenseSpencer99 -> notice
        LicenseTCL -> notice
        LicenseTTWL -> notice
        LicenseUnicodeDFS2015 -> notice
        LicenseOther _ -> unknown

-- | Whether an audience receives a part: what is distributed, if it receives
-- that, and what is embedded in a web application, which is sent to the
-- browser of everyone who uses it.
receives :: Conditions -> Bool
receives conditions = case (audienceBinaries (conditionsAudience conditions), audienceNetwork (conditionsAudience conditions), conditionsUse conditions) of
  (BinariesReceived, _, _) -> True
  (BinariesWithheld, NetworkInteraction, SectionEmbedded) -> True
  (BinariesWithheld, _, _) -> False

-- | What a license licensure does not know obliges us to, as the policy
-- declares it asks.
termsObligations :: Asks -> Conditions -> [Obligation]
termsObligations asks conditions = case asks of
  AsksNotice -> [ObligationNotice | receives conditions]
  AsksNothing -> []

-- | The licenses what is ours is offered under, as the licenses of what is
-- distributed and of what we hold the copyright of say, each a choice of
-- conjunctions, or that it is offered under none that licensure knows.
data OurWork
  = OurWorkLicensed !(NonEmpty (NonEmpty [License]))
  | OurWorkProprietary

-- | Whether what is ours may be offered under a license, as the whole of what
-- something under that license is compiled or loaded into: whether each part
-- of ours has a choice of licenses that each permit that.
mayBeCombinedUnder :: OurWork -> License -> Bool
mayBeCombinedUnder ourWork target = case ourWork of
  OurWorkProprietary -> False
  OurWorkLicensed packages -> all (any (all (`combinesInto` target))) packages

-- | Whether code under one license may be part of a whole offered under
-- another.
combinesInto :: License -> License -> Bool
combinesInto license target =
  let -- A whole offered under a version of a license or any later one may be
      -- offered under any of those versions.
      laterVersions :: [(License, [License])]
      laterVersions =
        [ (LicenseGPL2OrLater, [LicenseGPL2Only, LicenseGPL2OrLater, LicenseGPL3Only, LicenseGPL3OrLater]),
          (LicenseGPL3OrLater, [LicenseGPL3Only, LicenseGPL3OrLater]),
          (LicenseAGPL3OrLater, [LicenseAGPL3Only, LicenseAGPL3OrLater])
        ]
      versionsOf :: [License]
      versionsOf = fromMaybe [target] (lookup target laterVersions)
   in any (combinesIntoVersion license) versionsOf

-- | Whether code under one license may be part of a whole offered under one
-- version of another.
combinesIntoVersion :: License -> License -> Bool
combinesIntoVersion license target
  | license == target = True
  | otherwise =
      let -- What only asks for its notice combines into anything.
          permissive = True
          gpl2Targets = target `elem` (LicenseGPL2Only : LicenseGPL2OrLater : gpl3Targets)
       in case license of
            License0BSD -> permissive
            LicenseApache2WithLLVMException -> permissive
            LicenseBeerware -> permissive
            LicenseBrianGladman3Clause -> permissive
            LicenseBSD2Clause -> permissive
            LicenseBSD3Clause -> permissive
            LicenseBSL1 -> permissive
            LicenseBzip2106 -> permissive
            LicenseCC0 -> permissive
            LicenseCurl -> permissive
            LicenseICU -> permissive
            LicenseDtoa -> permissive
            LicenseHPNDMarkusKuhn -> permissive
            LicenseISC -> permissive
            LicenseMIT -> permissive
            LicenseMIT0 -> permissive
            LicenseNCSA -> permissive
            LicensePostgreSQL -> permissive
            LicensePublicDomain -> permissive
            LicenseSunPro -> permissive
            LicenseUnicode3 -> permissive
            LicenseUnicodeDFS2016 -> permissive
            LicenseUnlicense -> permissive
            LicenseWTFPL -> permissive
            LicenseX11 -> permissive
            LicenseZlib -> permissive
            LicenseArtistic1 -> False
            LicenseArtistic1Perl -> False
            LicenseArtistic2 -> gpl2Targets
            LicenseBlessing -> permissive
            LicenseBoehmGC -> permissive
            LicenseBSD2ClauseViews -> permissive
            LicenseBSD43Tahoe -> False
            LicenseEUPL12 -> gpl2Targets
            LicenseGPL1OrLater -> gpl2Targets
            LicenseInfoZIP -> permissive
            LicensePython2 -> permissive
            LicenseRSAMD -> False
            LicenseSleepycat -> gpl2Targets
            LicenseSpencer86 -> permissive
            LicenseSpencer99 -> permissive
            LicenseTCL -> permissive
            LicenseTTWL -> permissive
            LicenseUnicodeDFS2015 -> permissive
            LicenseRefHPSGISTL -> permissive
            LicenseRefMITSIPB -> permissive
            LicenseRefCostelloPunycode -> permissive
            LicenseRefRPIRC4 -> permissive
            -- Their advertising clauses are further restrictions than the
            -- GPL permits.
            LicenseBSD4Clause -> False
            LicenseBSD4ClauseUC -> False
            LicenseOpenSSL -> False
            -- Licenses for works other than code, which licensure takes as
            -- combining into nothing.
            LicenseCCBY4 -> False
            LicenseOFL11 -> False
            -- Apache 2.0 combines into version 3 of the GPL family, and not
            -- into version 2.
            LicenseApache2 -> target `elem` gpl3Targets
            LicenseGPL2Only -> False
            LicenseGPL2OrLater -> gpl2Targets
            LicenseGPL2OnlyWithGCCException20 -> target == LicenseGPL2Only
            LicenseGPL2OrLaterWithGCCException20 -> gpl2Targets
            -- Version 3 of the GPL and the AGPL each let their code be
            -- combined with the other's.
            LicenseGPL3Only -> target `elem` [LicenseAGPL3Only, LicenseAGPL3OrLater]
            LicenseGPL3OrLater -> target `elem` gpl3Targets
            LicenseGPL3OrLaterWithGCCException31 -> target `elem` gpl3Targets
            LicenseGPL3OrLaterWithBisonException22 -> target `elem` gpl3Targets
            LicenseAGPL3Only -> target `elem` [LicenseGPL3Only, LicenseGPL3OrLater]
            LicenseAGPL3OrLater -> target `elem` gpl3Targets
            -- The LGPL lets code under it be offered under the GPL instead.
            LicenseLGPL2Only -> gpl2Targets
            LicenseLGPL2OrLater -> gpl2Targets
            LicenseLGPL21Only -> gpl2Targets
            LicenseLGPL21OrLater -> gpl2Targets
            LicenseLGPL21OrLaterWithGCCException20 -> gpl2Targets
            LicenseLGPL3Only -> target `elem` gpl3Targets
            LicenseLGPL3OrLater -> target `elem` gpl3Targets
            -- The MPL lets code under it be combined with code under the GPL,
            -- which it names as a secondary license.
            LicenseMPL2 -> gpl2Targets
            LicenseOther _ -> False

-- | The licenses of version 3 of the GPL family that make a whole their own.
gpl3Targets :: [License]
gpl3Targets = [LicenseGPL3Only, LicenseGPL3OrLater, LicenseAGPL3Only, LicenseAGPL3OrLater]

-- | Why an obligation cannot be met for an audience.
data Unmet
  = -- | It needs that audience to receive the source of what is ours.
    UnmetWithoutOwnSource
  | -- | What is ours may not be offered under that license.
    UnmetOurWorkIncompatible
  | -- | No licenses page can meet it, and the policy does not declare how we
    -- do.
    UnmetUndeclared !Declaration
  deriving (Show, Eq)

-- | An obligation no licenses page can meet, which the policy declares how we
-- meet.
data Declaration
  = DeclarationAdvertisingAcknowledgement
  | DeclarationInstallationInformation
  deriving (Show, Eq)

renderDeclaration :: Declaration -> Text
renderDeclaration = \case
  DeclarationAdvertisingAcknowledgement -> "advertisingAcknowledgement"
  DeclarationInstallationInformation -> "installationInformation"

-- | Why we cannot meet an obligation towards an audience, if we cannot: a
-- notice and a source licensure lists, and patches come with the source, but
-- relinking and offering the whole of what something is part of needs that
-- audience to have the source of what is ours.
unmetBy :: Policy -> OurWork -> Audience -> Obligation -> Maybe Unmet
unmetBy policy ourWork audience obligation =
  let ownSource = case audienceOwnSource audience of
        OwnSourceReceived -> Nothing
        OwnSourceWithheld -> Just UnmetWithoutOwnSource
      declaredBy :: Declaration -> (Declared -> Maybe Text) -> Maybe Unmet
      declaredBy declaration field = maybe (Just (UnmetUndeclared declaration)) (const Nothing) (field (policyDeclared policy))
   in case obligation of
        ObligationNotice -> Nothing
        ObligationSource -> Nothing
        ObligationChangesStated -> Nothing
        ObligationRelinkable -> ownSource
        ObligationNetworkSource -> ownSource
        ObligationCombinedUnder license
          | mayBeCombinedUnder ourWork license -> ownSource
          | otherwise -> Just UnmetOurWorkIncompatible
        ObligationAdvertisingAcknowledgement -> declaredBy DeclarationAdvertisingAcknowledgement declaredAdvertisingAcknowledgement
        ObligationInstallationInformation -> declaredBy DeclarationInstallationInformation declaredInstallationInformation
