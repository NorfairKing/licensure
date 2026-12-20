# The one builder to call: what we do with what is distributed and for whom,
# what is ours, and what licensure cannot know about each part, in one place.
# It builds licenses.json, fulfilling the obligations.json that its first
# stage writes.
{ obligations, fulfil, entries }:
{
  # What we do with what is distributed, and for whom, by a name of our
  # choosing, as the acts of the first stage, but that the parts of each are
  # its own entries, written as those in parts are.
  acts
  # Those an act gives what it gives to, by a name of our choosing, each with
  # what else it receives and how it uses what it is given.
, audiences
  # What is ours: packages we build, as a list of names or a predicate on
  # them, packages whose whole copyright we hold, each with how we know, and
  # store paths in the runtime closure that are files of our own.
, ours ? { }
  # How we meet what no licenses page can, and what licenses licensure does
  # not know ask.
, policy ? { }
  # What licensure cannot know, or knows wrong, about each part, by its name.
, parts ? { }
  # Parts no walk finds, such as a web asset fetched with fetchurl, by name.
, extraParts ? { }
  # Libraries that are needed from outside the search path of the dynamic
  # loader, because the system provides them, by soname, each with why.
, systemLibraries ? { }
  # What licensure knows about parts many users distribute, in the form of
  # the two stages. [ref:Known]
, known ? import ./known.nix
  # The date by which every change made to a part before it was built was
  # made, as YYYY-MM-DD or as a flake's lastModifiedDate, where some of their
  # licenses ask for it; by default that of the revision of nixpkgs, where its
  # flake records it.
, modificationDate ? null
}:
let
  split = entries {
    inherit ours parts extraParts;
    actParts = builtins.mapAttrs (_: act: act.parts or { }) acts;
  };
  firstStage = obligations {
    acts = builtins.mapAttrs (name: act: act // { parts = split.actParts.${name}; }) acts;
    inherit audiences policy systemLibraries;
    inherit (split) isOurs ourPackageNames copyrightHeld ourPaths extraParts parts;
    knownParts = known.parts;
    knownLicenseTerms = known.licenseTerms or { };
    knownNixos = known.nixos or [ ];
    knownSplices = known.splices or (_: { });
  };
in
fulfil
  ({
    obligations = firstStage;
    inherit (split) fulfilments actFulfilments;
    knownFulfilments = known.fulfilments;
  } // (if modificationDate == null then { } else { inherit modificationDate; })) // {
  # What the builder returns keeps the first stage, for whoever reviews it.
  obligations = firstStage;
}
