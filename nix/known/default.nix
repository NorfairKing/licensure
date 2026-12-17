# What someone found looking through the sources of more parts that nixpkgs
# builds, of the versions named, as a user's entries: the code of other
# projects each holds, where its notices are, and that what nixpkgs builds it
# from is all of its source.
# Each file says one thing of many parts, so the entries of a part are merged
# from every file, and two files saying the same thing of one part fail, as
# one would replace the other unseen.
builtins.zipAttrsWith
  (name: entries: builtins.foldl'
    (merged: entry:
      let
        both = builtins.attrNames (builtins.intersectAttrs merged entry);
      in
      if both == [ ] then merged // entry
      else throw "nix/known: more than one file says ${builtins.concatStringsSep ", " both} of ${name}")
    { }
    entries)
  (map import [
    # What code of others the Perl distributions and the system libraries
    # hold, and where the notice of each is.
    ./perl-1.nix
    ./perl-2.nix
    ./perl-3.nix
    ./system-1.nix
    ./system-2.nix
    # What builds PostgreSQL that puts nothing into libpq.
    ./postgresql.nix
    # Where the notices of the parts themselves are.
    ./notices.nix
    # That their sources are all of them.
    ./sources.nix
  ])
