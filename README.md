# licensure

Check that what a set of Nix packages distributes may be distributed, and write
what a licenses page needs to list.

## How to use

Add the flake's `overlays.default`, which gives you `pkgs.licensure` with
both of its builders attached:

1. `obligations` builds `obligations.json`: every part of what you distribute,
   how it is used, under which licenses, and what those licenses oblige you to
   do towards each audience of your policy. It fails on any obligation that
   cannot be met for an audience, and on anything it cannot tell, saying what
   to declare. The licenses of your own work, which decide whether something
   under a copyleft license may be compiled into it, are those of what you
   distribute and of what you hold the copyright of.
2. `fulfil` builds `licenses.json`, which a licenses page reads: for each
   obligation, the notice text and the store paths of the source. It fails on
   any obligation nothing fulfils.

Both report every problem at once, including any declaration of yours that no
longer changes anything.

```nix
obligations = pkgs.licensure.obligations {
  # What is distributed.
  packages = [ pkgs.myapp ];

  # Packages whose store paths end up in the runtime closure only by being
  # spliced into a script, which no metadata leads to.
  extraRoots = [ pkgs.coreutils ];                          # default [ ]

  # Packages of ours, by package name, which we build, so that what they are
  # built with and compile in is ours to account for.
  isOurs = name: lib.hasPrefix "myapp" name;                # default: none

  # Packages whose whole copyright we hold, by package name, with how we
  # know, so that their own licenses do not bind us.
  copyrightHeld = { myapp = "No one else has contributed to it."; };  # default { }

  # Store paths in the runtime closure that are files of our own, which no
  # package outputs, such as one of our sources a package links to.
  ourPaths = [ ./desktop/myapp.desktop ];                    # default [ ]

  # What we do with what is distributed, and for whom. A part is accepted
  # exactly when every license it is under permits what we do with it, and
  # every obligation those licenses make towards every audience can be met:
  # a notice or a source always can; relinking when the audience receives
  # our source, or we declare how else we let them relink; offering the whole
  # under a copyleft license when they receive our source and our own
  # licenses allow it; permitting modification and reverse engineering of
  # the whole (LGPL) when our own licenses are free, or we declare it; and
  # what no licenses page can only when declared.
  policy = {
    audiences = {
      # Each says what it receives and how it uses what is distributed; all
      # default to false.
      customers = {
        binaries = true;     # receives what is distributed
        ourSource = true;    # receives the source of what is ours
        advertising = false; # we advertise what is distributed to them
        userProduct = false; # receives it in a consumer device (GPL 3)
      };
      # Uses it over a network without receiving it (AGPL), and receives
      # what is embedded in web pages.
      visitors.network = true;
    };
    # How we meet what no licenses page can, where an audience asks for it.
    declared = {
      advertisingAcknowledgement = "Our advertising acknowledges it.";
      installationInformation = "We publish how to install a modified version.";
      modificationPermitted = "Our terms permit modifying it for one's own use, and reverse engineering it to debug that.";
      relinkable = "We give those without our source its object files to relink it with.";
    };                                                      # default { }
    # What licenses licensure does not know ask, where you read them: a
    # notice, or nothing. One not declared permits nothing, so is refused.
    licenses."LicenseRef-Rich-Salz" = {
      asks = "notice";
      reason = "It only asks that its copyright notice be kept.";
    };                                                      # default { }
  };

  # What licensure cannot know, or knows wrong, about a part, by its name.
  parts = {
    # Where nixpkgs is wrong about its licenses, and why, for whoever reads
    # obligations.json.
    some-c-library = {
      licenses = [ "LGPL-2.1-or-later" ];
      reason = "Its library is LGPL, and its programs, which we do not ship, are GPL.";
    };
    # Whose each foreign file is that a Haskell package compiles or
    # includes, by path; one ending in a slash is everything under it, and
    # ./ every file.
    my-c-binding.cSources.own = [ "cbits/binding.c" "include/binding.h" ];
    another-binding.cSources = {
      own = [ "cbits/hash.c" ];
      vendored = [ { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash/" ]; } ];
    };
    # What code of other projects anything else holds, and how that was found.
    some-c-library.vendored = {
      code = [ { name = "zlib"; licenses = [ "Zlib" ]; } ];
      reason = "Its third_party holds a copy of zlib, and nothing else of others.";
    };
    # An obligation licensure derives that does not apply, or one it misses:
    # notice, source, or networkSource, the source owed to those who use what
    # is distributed over a network, where they never interact with it.
    some-library.obligations = { source = false; reason = "..."; };
    some-tool.obligations = { networkSource = false; reason = "Only our machines run it."; };
    # How it is used, where the walk and the dynamic loader cannot tell:
    # static, dynamic, shipped, or none.
    QuickCheck.use = { is = "none"; reason = "Only the tests of aeson take it."; };
    # How the dependencies it vendors where no walk can see are accounted for.
    a-rust-tool.opaque = "Its crates are in extraParts.";
    # Which choice its licenses leave it is used under, where licensure would
    # take another.
    some-crate.choice = { licenses = [ "Apache-2.0" ]; reason = "..."; };
    # Foreign files a crate's build script never compiles.
    some-sys-crate = {
      cSources = {
        vendored = [ { name = "libfoo"; licenses = [ "MIT" ]; files = [ "libfoo/" ]; } ];
        unused = [ "libfoo/win32/" ];
      };
      reason = "Its build script compiles libfoo, but its Windows port only on Windows.";
    };
  };                                                        # default { }

  # Libraries needed from outside the dynamic loader's search path, by
  # soname, and why.
  systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";  # default { }

  # Parts no walk finds, such as a web asset fetched with fetchurl.
  extraParts = [
    { name = "bulma"; version = "1.0.4"; licenses = [ "MIT" ]; use = "embedded"; }
  ];                                                        # default [ ]
};

licenses = pkgs.licensure.fulfil {
  inherit obligations;
  # How an obligation is fulfilled where licensure cannot tell, by part name,
  # or by name@version where parts of one name need different ones.
  fulfilments = {
    # Which license files at the root of its source make its notice, and which
    # are about nothing distributed.
    # Every license file must be one or the other wherever there is a choice:
    # where there are several, or the part is under several licenses, or
    # licenses someone overrode.
    # And that the source of a part that owes it is all of it, or what is.
    some-c-library = {
      licenseFiles = [ "COPYING.LIB" ];
      excludedLicenseFiles = [ "COPYING" ];
      sources.reason = "nixpkgs builds it from its src and patches alone.";
      reason = "COPYING is the license of its programs, which are not shipped.";
    };
    # Where the notice of code a library vendors is, or that it is among the
    # library's own license files.
    another-binding.vendored.xxHash.noticeFiles = [ "xxhash.h" ];
    yet-another-binding.vendored.libfoo.inPartLicenseFiles = true;
    # A notice given outright, of a part or of the code of others it holds.
    bulma.text = ./bulma-LICENSE;
    a-tool.vendored.languages.texts = [ ./tokei-LICENCE-MIT ];
    # One version of a part of a name that another part shares.
    "zstd@0.1.3.0".licenseFiles = [ "LICENSE" ];
  };                                                        # default { }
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
