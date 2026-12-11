# The one builder to call: what is distributed, what is ours, what we do with
# it and for whom, and what licensure cannot know about each part, in one
# place.
# It builds licenses.json, with obligations.json, what its first stage
# writes, as its obligations.
{ obligations, fulfil, entries }:
{
  # What is distributed.
  packages
  # Packages whose store paths end up in the runtime closure without any
  # walked package taking them as an input, such as one spliced into a script.
, extraRoots ? [ ]
  # What is ours: packages we build, as a list of names or a predicate on
  # them, packages whose whole copyright we hold, each with how we know, and
  # store paths in the runtime closure that are files of our own.
, ours ? { }
  # What we do with what is distributed, and for whom.
, policy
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
  # made, as YYYY-MM-DD, where some of their licenses ask for it; by default
  # that of the revision of nixpkgs, where its flake records it.
, modificationDate ? null
}:
let
  split = entries { inherit ours parts extraParts; };
  firstStage = obligations {
    inherit packages extraRoots policy systemLibraries;
    inherit (split) isOurs copyrightHeld ourPaths extraParts parts;
    knownParts = known.parts;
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
