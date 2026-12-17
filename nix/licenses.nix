# The one builder to call: what we do with what is distributed and for whom,
# what is ours, and what licensure cannot know about each part, in one place.
# It builds licenses.json, with obligations.json, what its first stage
# writes, as its obligations.
{ obligations, fulfil, entries }:
{
  # What we do with what is distributed, and for whom, by a name of our
  # choosing: each act hands on the runtime closure of the packages it gives
  # to the audiences it names in its to.
  acts ? null
  # What is distributed, given to every audience, for what one act would say.
, packages ? null
  # Those an act gives what it gives to, by a name of our choosing, each with
  # what else it receives and how it uses what it is given.
, audiences
  # Packages whose store paths end up in the runtime closure without any
  # walked package taking them as an input, such as one spliced into a script.
, extraRoots ? [ ]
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
  split = entries { inherit ours parts extraParts; };
  firstStage = obligations {
    inherit acts packages audiences extraRoots policy systemLibraries;
    inherit (split) isOurs copyrightHeld ourPaths extraParts parts;
    knownParts = known.parts;
    knownLicenseTerms = known.licenseTerms or { };
  };
in
fulfil
  ({
    obligations = firstStage;
    inherit (split) fulfilments;
    knownFulfilments = known.fulfilments;
  } // (if modificationDate == null then { } else { inherit modificationDate; })) // {
  obligations = firstStage;
}
