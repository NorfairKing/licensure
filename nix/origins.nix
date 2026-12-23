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
  # The URLs of every mirror a mirror:// URL can name, by its name, but for
  # what fails to evaluate, as hashedMirrors does, which nixpkgs takes from
  # its config instead.
  mirrors = lib.filterAttrs (_: urls: (builtins.tryEval (builtins.deepSeq urls urls)).success)
    (import (path + "/pkgs/build-support/fetchurl/mirrors.nix"));
  # The shell script fetchpatch runs on every patch it fetches, which
  # normalises it, but changes nothing it applies, as against what its
  # arguments add to it, such as reversing the patch, by what fetchpatch
  # gives fetchurl when given nothing but a URL.
  patchNormalisation = (import (path + "/pkgs/build-support/fetchpatch") { inherit lib; fetchurl = args: args; patchutils = null; } { url = ""; }).postFetch;
  # The URLs fetchurl tries for one it is given, with a mirror:// URL as every
  # mirror it names, or as it is where licensure does not know that mirror.
  resolved = url:
    let
      mirrored = builtins.match "mirror://([^/]+)/(.*)" url;
      named = mirrors.${builtins.head mirrored} or [ ];
    in
    if mirrored == null || named == [ ] then [ url ]
    else map (mirror: "${mirror}${builtins.elemAt mirrored 1}") named;
  # What a fixed-output derivation fixes its output to, in SRI form, by the
  # attributes it was given.
  hashOf = attrs:
    builtins.convertHash ({ hash = attrs.outputHash; toHashFormat = "sri"; }
      // lib.optionalAttrs ((attrs.outputHashAlgo or "") != "" && attrs.outputHashAlgo != null) { hashAlgo = attrs.outputHashAlgo; });
  nixpkgsRoot = "${toString path}/";
  # [check:ref ManifestFormat]
  # [check:ref FetchOrigin]
  originOf = src:
    if lib.isDerivation src
    then
      let
        # What the derivation was given itself, as its passthru can say what
        # another derivation was given, as applyPatches passes on that of its
        # src.
        attrs = src.drvAttrs;
        # fetchgit checks out only the directory its rootDir names, so its
        # hash is that directory's alone, and only what its sparseCheckout
        # names, which is that directory unless it says otherwise, where its
        # hash is of no directory of the repository.
        rootDir = attrs.rootDir or "";
        checkout = repository: revision:
          if !(builtins.elem (attrs.sparseCheckout or [ ]) [ [ ] (lib.optional (rootDir != "") rootDir) ])
          then null
          else { git = { inherit repository revision; } // (if rootDir == "" then { hash = hashOf attrs; } else { subpath = lib.removeSuffix "/" rootDir; }); };
      in
      # Only what a fixed-output derivation makes is what it fetched.
      if (attrs.outputHash or "") == ""
      then null
      # fetchFromGitHub and its like fetch an archive of a revision, but say
      # which repository and revision that is too, which outlive the archive.
      else if src ? gitRepoUrl && (attrs ? rev || attrs ? tag)
      then checkout src.gitRepoUrl (attrs.rev or attrs.tag)
      # fetchgit, by the arguments that only it takes.
      else if attrs ? leaveDotGit && attrs ? url && attrs ? rev
      then checkout attrs.url attrs.rev
      # What fetchurl ran on what it fetched, which its hash is of, where that
      # is more than fetchpatch's normalising, which changes nothing a patch
      # applies, such as reversing it.
      # fetchzip downloads what it fetches beside its output and unpacks it
      # there, which is what its hash is of, as a licenses page says.
      else if (attrs.urls or [ ]) != [ ]
      then {
        fetched = { urls = lib.concatMap resolved attrs.urls; hash = hashOf attrs; }
          // lib.optionalAttrs (!(attrs.downloadToTemp or false) && !(builtins.elem (attrs.postFetch or "") [ "" patchNormalisation ])) {
          postFetch = builtins.unsafeDiscardStringContext attrs.postFetch;
        };
      }
      else null
    else if builtins.isPath src && nixpkgsRevision != null && lib.hasPrefix nixpkgsRoot (toString src)
    then { nixpkgs = { revision = nixpkgsRevision; path = lib.removePrefix nixpkgsRoot (toString src); }; }
    else null;
  # The output of a derivation that a source given as a string is, or is a
  # directory of, as a package of a repository that holds several is built
  # from its directory there, where the string's context names that output
  # alone, or null.
  # Where that can be fetched from only the derivation's .drv file says,
  # which a flake's pure evaluation cannot read, so the second stage reads
  # it, which this makes its build depend on.
  # [check:ref ManifestFormat]
  withinOf = src:
    let
      context = builtins.getContext src;
      drvPath = builtins.head (builtins.attrNames context);
      outputs = context.${drvPath}.outputs or [ ];
    in
    if !(builtins.isString src) || builtins.length (builtins.attrNames context) != 1 || builtins.length outputs != 1 then null
    else {
      derivation = builtins.appendContext drvPath { ${drvPath} = { path = true; }; };
      output = builtins.head outputs;
    };
in
{
  inherit mirrors patchNormalisation;
  # A source as the stages read it: its store path, which only they read,
  # and where it can be fetched, where that is known, or else the output of
  # a derivation it is, or is inside, which may say.
  sourceOf = src:
    let
      origin = originOf src;
      within = withinOf src;
    in
    { path = "${src}"; inherit origin; } // lib.optionalAttrs (origin == null && within != null) { inherit within; };
}
