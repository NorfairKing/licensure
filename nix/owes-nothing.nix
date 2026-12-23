# The check that what we do owes nothing to anyone, for what nothing is set up
# to meet an obligation of, such as machines that run a service with no
# licenses page of their own.
# It passes where every part's licenses permit what we do with it, and ask
# nothing of us towards anyone we do it for: no notice, no source and nothing
# else, under a network clause or any other.
# It fails on anything licensure cannot tell, as the builder of
# nix/licenses.nix does, and on every obligation, saying which license and
# clause ask it.
# Its output is obligations.json, which lists the parts and owes nothing, and
# no licenses page is made of it.
#
# It takes the arguments of nix/licenses.nix, but for those only a licenses
# page or a fact of the policy uses, each as that documents it.
# What an extra part whose use is served owes is not counted, as whoever
# makes the program that serves it meets that where they distribute it,
# such as with that program's own licenses page; whether its licenses permit
# serving it still is.
{ obligations, entries }:
{ acts
  # Each must say advertising and userProduct, as some licenses ask more
  # where we advertise to them or hand them a consumer product, and may say
  # commercial, false where we neither charge them nor use what we do in
  # commerce towards them, as some licenses permit less where we do.
, audiences
, ours ? { }
  # Only licenseTerms, as no fact of how we distribute meets anything where
  # nothing may be owed.
, policy ? { }
, parts ? { }
, extraParts ? { }
, systemLibraries ? { }
, known ? import ./known.nix
, nixpkgsRevision ? null
}:
let
  split = entries {
    inherit ours parts extraParts;
    actParts = builtins.mapAttrs (_: act: act.parts or { }) acts;
  };
  # What entries of parts say of how a licenses page meets what a part owes,
  # but for extra parts, whose entries also say how one does elsewhere, such
  # as where what is served is listed by whoever makes what serves it.
  fulfilled = builtins.filter (name: !(extraParts ? ${name})) (builtins.attrNames split.fulfilments) ++ builtins.concatMap builtins.attrNames (builtins.attrValues split.actFulfilments);
  checkedPolicy =
    let
      stated = builtins.attrNames (removeAttrs policy [ "licenseTerms" ]);
    in
    if stated != [ ]
    then throw "licensure: policy: ${builtins.concatStringsSep ", " stated}: no fact of how we distribute meets anything where nothing may be owed; leave it out"
    else policy;
in
if fulfilled != [ ]
then throw "licensure: parts: ${builtins.concatStringsSep ", " fulfilled}: say only what each is and how it is used, as how a licenses page meets what is owed changes nothing where nothing may be owed"
else
  obligations ({
    acts = builtins.mapAttrs (name: act: act // { parts = split.actParts.${name}; }) acts;
    audiences = builtins.mapAttrs
      (name: audience:
        if audience ? owes
        then throw "licensure: audiences.${name}.owes: every audience of this check is owed nothing; leave it out"
        else audience // { owes = "nothing"; })
      audiences;
    policy = checkedPolicy;
    inherit systemLibraries;
    inherit (split) isOurs ourPackageNames ourDerivations copyrightHeld ourPaths extraParts parts;
    knownParts = known.parts;
    knownLicenseTerms = known.licenseTerms or { };
    knownNixos = known.nixos or [ ];
    knownSplices = known.splices or (_: { });
  } // (if nixpkgsRevision == null then { } else { inherit nixpkgsRevision; }))
