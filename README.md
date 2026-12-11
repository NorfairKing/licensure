# licensure

Check that what a set of Nix packages distributes may be distributed, and write
what a licenses page needs to list.

## How to use

Add the flake's `overlays.default`, and call `pkgs.licensure.licenses`.
It builds `licenses.json`, which a licenses page reads, and keeps
`obligations.json`, which says why each part owes what it owes, as its
`obligations`.

It fails on anything it cannot tell, saying what to declare, on any part whose
licenses do not permit what you do with it, and on any obligation that cannot
be met for an audience.
It reports every problem at once, including any declaration of yours that no
longer changes anything.

```nix
licenses = pkgs.licensure.licenses {
  # What is distributed.
  packages = [ pkgs.myapp ];

  # Packages whose store paths end up in the runtime closure only by being
  # spliced into a script, which no metadata leads to.
  extraRoots = [ pkgs.coreutils ];                          # default [ ]

  # What is ours.
  ours = {
    # Packages we build, by name, as a list or a predicate, so that what they
    # are built with and compile in is ours to account for.
    packages = name: lib.hasPrefix "myapp" name;            # default [ ]
    # Packages whose whole copyright we hold, with how we know, so that their
    # own licenses do not bind us.
    copyrightHeld.myapp = "No one else has contributed to it.";  # default { }
    # Files of our own in the runtime closure that no package outputs.
    paths = [ ./desktop/myapp.desktop ];                     # default [ ]
  };

  # What we do with what is distributed, and for whom.
  policy = {
    audiences = {
      # What each receives and how it uses what is distributed; all default
      # to false.
      customers = {
        binaries = true;     # receives what is distributed
        ourSource = true;    # receives the source of what is ours
        advertising = false; # we advertise what is distributed to them
        userProduct = false; # receives it in a consumer device (GPL 3)
      };
      # Uses it over a network without receiving it, and receives what is
      # embedded in web pages.
      visitors.network = true;
    };
    # How we meet what no licenses page can, where a license asks for it.
    # Relinking is met by an audience receiving our source, or by this, and
    # permitting modification and reverse engineering by our own licenses
    # being free, or by this.
    declared = {
      relinkable = "We give those without our source its object files to relink it with.";
      modificationPermitted = "Our terms permit modifying it for one's own use, and reverse engineering it to debug that.";
      advertisingAcknowledgement = "Our advertising acknowledges it.";
      installationInformation = "We publish how to install a modified version.";
    };                                                      # default { }
    # What licenses licensure does not know ask, where you read them: a
    # notice, or nothing, which also says they restrict nothing further.
    # One not declared permits nothing, so a part under it is refused.
    licenses."LicenseRef-Rich-Salz" = {
      asks = "notice";
      reason = "It only asks that its copyright notice be kept.";
    };                                                      # default { }
  };

  # What licensure cannot know, or knows wrong, about a part, by its name, or
  # by name@version for one version of it. Every key is optional; reason says
  # why, for whoever reads obligations.json.
  parts = {
    some-c-library = {
      # Where nixpkgs is wrong about its licenses.
      licenses = [ "LGPL-2.1-or-later" ];
      # Which license files at the root of its source make its notice, and
      # which are about nothing distributed, wherever there is a choice.
      licenseFiles = [ "COPYING.LIB" ];
      excludedLicenseFiles = [ "COPYING" ];
      reason = "Its library is LGPL, and COPYING is the license of its programs, which are not shipped.";
      # That what nixpkgs builds it from is all of its source, or what is.
      sources.reason = "nixpkgs builds it from its src and patches alone.";
      # What code of other projects it holds, how that was found, and where
      # the notice of each is.
      vendored = {
        code = [ { name = "zlib"; licenses = [ "Zlib" ]; } ];
        reason = "Its third_party holds a copy of zlib, and nothing else of others.";
        zlib.noticeFiles = [ "third_party/zlib/zlib.h" ];
      };
    };
    # Whose each foreign file is that a Haskell package or a crate compiles or
    # includes, by path: one ending in a slash is everything under it, and ./
    # every file.
    my-c-binding.cSources.own = [ "cbits/binding.c" "include/binding.h" ];
    another-binding = {
      cSources = {
        own = [ "cbits/hash.c" ];
        vendored = [ { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash/" ]; } ];
        unused = [ "xxHash/tests/" ];
      };
      reason = "Its tests are never compiled.";
      vendored.xxHash.noticeFiles = [ "xxHash/xxhash.h" ];
    };
    # A notice given outright, where its source holds none.
    a-tool.text = ./a-tool-LICENSE;
    # An obligation licensure derives that does not apply: notice, source, or
    # networkSource, the source owed to those who use what is distributed over
    # a network, where they never interact with it.
    some-tool.obligations = { networkSource = false; reason = "Only our machines run it."; };
    # How it is used, where the walk and the dynamic loader cannot tell:
    # static, dynamic, shipped, or none.
    QuickCheck.use = { is = "none"; reason = "Only the tests of aeson take it."; };
    # How the dependencies it vendors where no walk can see are accounted for.
    a-rust-tool.opaque = "Its crates are listed as parts of their own.";
    # Which choice its licenses leave it is used under, where licensure would
    # take another.
    some-crate.choice = { licenses = [ "Apache-2.0" ]; reason = "..."; };
    # One version of a part of a name that another version shares.
    "zstd@0.1.3.0".licenseFiles = [ "LICENSE" ];
    # A part no walk finds, such as a web asset fetched with fetchurl.
    bulma = {
      extra = { version = "1.0.4"; licenses = [ "MIT" ]; use = "embedded"; };
      text = ./bulma-LICENSE;
    };
  };                                                        # default { }

  # Libraries needed from outside the dynamic loader's search path, by
  # soname, and why.
  systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";  # default { }
};
```

`licenses.json` looks like this:

```json
{
  "static":   [<part>],
  "dynamic":  [<part>],
  "shipped":  [<part>],
  "embedded": [<part>]
}
```

with `<part>` being
`{ "name", "version", "licenses", "text", "vendored": [{ "name", "licenses", "text" }], "sources" }`.
Refer to it from what you distribute, so that the sources it names come along.
A Haskell program reads it with `Licensure.readLicenses` from the `licensure`
library.
