# What licensure's own release, and checks.known, do and declare.
{
  # Built from this repository and its author's own libraries, so what they
  # are built with is licensure's release to account for.
  ours.packages = [ "licensure" "licensure-known-check" "licensure-known-rust" "licensure-known-tools" "opt-env-conf" ];
  # opt-env-conf is under the LGPL, which asks for its source, and is built
  # from its src alone, beside the other parts it is built with.
  parts.opt-env-conf.sources.reason = "Its src is all it is built from, beside the other parts it is built with.";
  # licensure is distributed to whoever installs it, and its source is
  # published with every release of it.
  policy.audiences.users = {
    binaries = true;
    ourSource = true;
  };
  # How licensure's release meets what the licenses of what it is built with
  # ask that no licenses page can show, which the e2e programs, as a
  # distributor of each would build them with a flake, meet the same way.
  policy.declared = {
    noFurtherRestrictions = "What is distributed is offered under no terms that restrict what the licenses of its parts let anyone do with them, and no technical measure stops anyone running a modified version of any of it.";
    noConflictingObligations = "No patent license, judgment or agreement binds whoever distributes it about any of what is distributed.";
    runtimeNotices = "No program of ours shows copyright notices as it runs. Programs of others shipped as nixpkgs builds them, such as GNU hello, bash or libpsl's psl, show their own alone with --version, and load the libraries under the LGPL they use from files of their own, which we take not to make them works holding those libraries, whose notices the LGPL would ask among theirs. Where a program of others that nixpkgs modifies reads commands interactively, as bash does, it shows the legal notices its authors' release shows, which nixpkgs' changes keep.";
    changesLicensed = "Every change made to a part before it is built is nixpkgs' own, which nixpkgs offers under its MIT license, which lets it be offered under the part's license, or one its upstream or Hackage publishes with the part.";
    buildScripts = "The flake that what is distributed is built from is published with it, with the revision of nixpkgs it pins, whose expressions and stdenv are the scripts that control the compilation and installation of every part.";
    eligibleCompilation = "nixpkgs' compilers compile all of what is distributed and of what it loads, GCC, GHC and rustc, which are GPL-compatible free software, without any plugin.";
  };
}
