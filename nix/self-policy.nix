# What licensure's own release does and declares, which licensure's checks
# reuse as a distributor's policy.
{
  # Both are written by licensure's author, so they are ours, and their
  # dependencies count as what licensure's release distributes.
  ours.packages = [ "licensure" "opt-env-conf" ];
  # opt-env-conf is under the LGPL, which asks for its source, and is built
  # from its src alone, beside the other parts it is built with.
  parts.opt-env-conf.sources.reason = "Its src is all it is built from, beside the other parts it is built with.";
  # licensure is distributed to whoever installs it, and its source is
  # published with every release of it.
  audiences.users = {
    ourSource = true;
    advertising = false;
    userProduct = false;
  };
  # How licensure's release meets what its parts' licenses ask that no
  # licenses page can show.
  policy.declared = {
    noFurtherRestrictions = "What is distributed is offered under no terms that restrict what the licenses of its parts let anyone do with them, and no technical measure stops anyone running a modified version of any of it.";
    noConflictingObligations = "No patent license, judgment or agreement binds whoever distributes it about any of what is distributed.";
    runtimeNotices = "No program of ours shows copyright notices as it runs.";
    changesLicensed = "Every change made to a part before it is built is nixpkgs' own, which nixpkgs offers under its MIT license, which lets it be offered under the part's license, or one its upstream or Hackage publishes with the part.";
    buildScripts = "The flake that what is distributed is built from is published with it, with the revision of nixpkgs it pins, whose expressions and stdenv are the scripts that control the compilation and installation of every part.";
  };
}
