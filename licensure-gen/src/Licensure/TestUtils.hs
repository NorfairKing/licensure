{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.TestUtils
  ( exampleLicenses,
    emptyManifest,
    emptyFulfilments,
  )
where

import qualified Data.Map.Strict as Map
import Licensure
import Licensure.Fulfilments
import Licensure.Manifest
import Path (absdir)

-- | A short list of the kind the check writes, for a program that reads one
-- to test against, because a real one moves whenever nixpkgs does.
exampleLicenses :: Licenses
exampleLicenses =
  Licenses
    { licensesStatic =
        Map.fromList
          [ ( "aeson",
              Part
                { partVersion = "2.2.3.0",
                  partLicenses = [LicenseBSD3Clause],
                  partText = Just "Copyright (c) 2011, MailRank, Inc.",
                  partVendored = [],
                  partSources = []
                }
            ),
            ( "libyaml-clib",
              Part
                { partVersion = "0.2.5",
                  partLicenses = [LicenseMIT],
                  partText = Nothing,
                  partVendored =
                    [ VendoredPart
                        { vendoredPartName = "libyaml",
                          vendoredPartLicenses = [LicenseMIT],
                          vendoredPartText = Just "Copyright (c) 2006-2016 Kirill Simonov"
                        }
                    ],
                  partSources = []
                }
            )
          ],
      licensesDynamic =
        Map.fromList
          [ ( "glibc",
              Part
                { partVersion = "2.42",
                  partLicenses = [LicenseLGPL21OrLater],
                  partText = Nothing,
                  partVendored = [],
                  partSources = ["/nix/store/6zxixmszg0vbhpaa8rxwfr05by9axj68-glibc-2.42.tar.xz"]
                }
            )
          ],
      licensesShipped =
        Map.fromList
          [ ( "bash",
              Part
                { partVersion = "5.3p9",
                  partLicenses = [LicenseGPL3OrLater],
                  partText = Nothing,
                  partVendored = [],
                  partSources =
                    [ "/nix/store/kwm524zjlnnq4yfhhmb5r14f2wxf8a2j-bash-5.3.tar.gz",
                      "/nix/store/2dq4hzsxkjycb5rw0hhn0ri9a6b0v1yp-bash53-001"
                    ]
                }
            )
          ],
      licensesEmbedded =
        Map.fromList
          [ ( "bulma",
              Part
                { partVersion = "1.0.4",
                  partLicenses = [LicenseMIT],
                  partText = Just "Copyright (c) 2023 Jeremy Thomas",
                  partVendored = [],
                  partSources = []
                }
            )
          ]
    }

-- | A manifest whose policy accepts MIT and CC0-1.0 for what is compiled in,
-- and which lists nothing, for a test to add what it is about to.
emptyManifest :: Manifest
emptyManifest =
  Manifest
    { manifestPolicy =
        Policy
          { policyAllowedStaticLicenses = [LicenseMIT, LicenseCC0],
            policyAllowedDynamicLicenses = []
          },
      manifestPackages = [],
      manifestParts = Map.empty,
      manifestKnown = Map.empty,
      manifestExtraParts = [],
      manifestOpaque = []
    }

-- | Fulfilments that say nothing, for a test to add what it is about to.
emptyFulfilments :: Fulfilments
emptyFulfilments =
  Fulfilments
    { fulfilmentsSpdxDir = [absdir|/spdx|],
      fulfilmentsParts = Map.empty,
      fulfilmentsKnown = Map.empty
    }
