# Where each source a part is built from can be fetched, by what the
# derivation that fetches it says, for a licenses page to point at rather
# than carry the source itself.
# [check:ref ManifestFormat]
{ lib
  # The root of the nixpkgs that builds the parts, where the files it keeps
  # beside its expressions are.
, path
  # The revision of that nixpkgs, without which a file of it has no origin.
, nixpkgsRevision
}:
let
  mirrors = import (path + "/pkgs/build-support/fetchurl/mirrors.nix");
  # The URLs fetchurl tries for one it is given, with a mirror:// URL as every
  # mirror it names, or as it is where licensure does not know that mirror.
  resolved = url:
    let
      mirrored = builtins.match "mirror://([^/]+)/(.*)" url;
      named = mirrors.${builtins.head mirrored} or [ ];
    in
    if mirrored == null || named == [ ] then [ url ]
    else map (mirror: "${mirror}${builtins.elemAt mirrored 1}") named;
  # What a fixed-output derivation fixes its output to, in SRI form.
  hashOf = src:
    if (src.outputHash or "") == "" then null
    else
      builtins.convertHash ({ hash = src.outputHash; toHashFormat = "sri"; }
        // lib.optionalAttrs ((src.outputHashAlgo or "") != "" && src.outputHashAlgo != null) { hashAlgo = src.outputHashAlgo; });
  nixpkgsRoot = "${toString path}/";
  # [check:ref ManifestFormat]
  originOf = src:
    if lib.isDerivation src
    then
    # fetchFromGitHub and its like fetch an archive of a revision, but say
    # which repository and revision that is too, which outlive the archive.
      if src ? gitRepoUrl && (src ? rev || src ? tag)
      then { git = { repository = src.gitRepoUrl; revision = src.rev or src.tag; hash = hashOf src; }; }
      # fetchgit, by the arguments that only it takes.
      else if src ? leaveDotGit && src ? url && src ? rev
      then { git = { repository = src.url; revision = src.rev; hash = hashOf src; }; }
      else if (src.urls or [ ]) != [ ]
      then { fetched = { urls = lib.concatMap resolved src.urls; hash = hashOf src; }; }
      else null
    else if builtins.isPath src && nixpkgsRevision != null && lib.hasPrefix nixpkgsRoot (toString src)
    then { nixpkgs = { revision = nixpkgsRevision; path = lib.removePrefix nixpkgsRoot (toString src); }; }
    else null;
in
{
  # A source as the stages read it: its store path, which only they read,
  # and where it can be fetched, where that is known.
  sourceOf = src: { path = "${src}"; origin = originOf src; };
}
