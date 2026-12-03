# licensure

Check that what a set of Nix packages distributes may be distributed, and
write what a licenses page needs to list.

**Status: not ready yet.**

licensure works in two stages, each with its own builder, output and
overrides, because in either one you may know better than the tool:

1. **What we owe** (`obligations`): which parts are distributed, how each is
   used, under which licenses, and so what those licenses oblige us to do:
   show a notice, ship the source.
   It refuses what the policy does not accept.
2. **Whether we pay it** (`fulfil`): for each obligation, what fulfils it: a
   notice text, the store paths of a source.
   It refuses any obligation nothing fulfils.

## How it finds what is distributed

Everything follows from the conventions of nixpkgs and from the built
closure, not from any language's package metadata:

- What the distributed packages link against: their `buildInputs` and
  `propagatedBuildInputs`, and from there only `propagatedBuildInputs`.
- How each part is used, from the runtime closure and `readelf`:
  - **dynamic**: in the closure, and loaded by the dynamic loader;
  - **shipped**: in the closure, and not loaded;
  - **static**: linked against, but not in the closure, so compiled in;
  - **embedded**: declared by you, because no walk finds it.
- Licenses come from `meta.license`.
- What each license obliges us to is something licensure knows, per license.
  A license it does not know is taken to oblige us to everything.

The one thing that needs a build system's knowledge is which files of a
source are compiled in, so that code vendored from other projects is
accounted for.
For a Haskell library, licensure reads that from its cabal file.

Rust, Go and Node packages vendor their dependencies in one fixed-output
derivation, which licensure cannot see into, so it refuses them for now.

## Usage

Add the flake's `overlays.default`, which gives you `pkgs.licensure` with
both builders attached.

```nix
obligations = pkgs.licensure.obligations {
  # What is distributed. Always ours.
  packages = [ pkgs.myapp ];

  # Packages whose store paths end up in the runtime closure only by being
  # spliced into a script, which no metadata leads to.
  extraRoots = [ pkgs.coreutils ];                          # default [ ]

  # Dependencies we hold the copyright of, by package name.
  isOurs = name: lib.hasPrefix "myapp-" name;               # default: none

  policy = {
    # Licenses accepted for what is compiled in. None may ask for the source,
    # because the source of what is compiled in is never shipped.
    allowedStaticLicenses = [ "MIT" "BSD-3-Clause" ];
    # Licenses accepted, beyond those, for what is loaded or shipped.
    allowedDynamicLicenses = [ "LGPL-2.1-only" ];           # default [ ]
  };

  # What licensure cannot know, or knows wrong, about a part, by its name.
  parts = {
    # Where nixpkgs is wrong about its licenses.
    xz.licenses = [ "0BSD" ];
    # Whose the C is that a Haskell library compiles.
    zlib.cSources.own = true;
    hashable.cSources = {
      own = true;
      vendored = [ { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; } ];
    };
    # An obligation licensure derives that does not apply, or one it misses.
    some-library.obligations = { source = false; reason = "..."; };
  };                                                        # default { }

  # Parts no walk finds, such as a web asset fetched with fetchurl.
  extraParts = [
    { name = "bulma"; version = "1.0.4"; licenses = [ "MIT" ]; use = "embedded"; }
  ];                                                        # default [ ]
};

licenses = pkgs.licensure.fulfil {
  inherit obligations;
  # How an obligation is fulfilled where licensure cannot tell, by part name.
  fulfilments = {
    # Which license files at the root of its source make its notice.
    glibc.licenseFiles = [ "COPYING.LIB" "LICENSES" ];
    # Where the notice of code a library vendors is.
    hashable.vendored.xxHash.noticeFiles = [ "xxHash-0.8.3/xxhash.h" ];
    # A notice given outright.
    bulma.text = ./bulma-LICENSE;
  };                                                        # default { }
};
```

Both stages report every problem at once, including any override or
fulfilment that no longer matches anything, so that none of them go stale.

## Outputs

`obligations` builds `obligations.json`: every part, how it is used, its
licenses, what it owes, and which of that a person decided rather than
licensure.
It is there to be read and argued with, and is not yet promised stable.

`fulfil` builds `licenses.json`, the stable format, for a licenses page to
read:

```json
{
  "static":   { "<name>": <part> },
  "dynamic":  { "<name>": <part> },
  "shipped":  { "<name>": <part> },
  "embedded": { "<name>": <part> }
}
```

with `<part>` being
`{ "version", "licenses", "text", "vendored": [{ "name", "licenses", "text" }], "sources" }`.
A part appears only when it owes something.
`sources` are the store paths of its source and patches where its license
asks for them, so referring to this file brings them along.

A Haskell program reads it with the `licensure` library's `Licensure` module:
`readLicenses`, and `licensesSection` per `Section`.

## Development

1. `cabal build all`
2. `cabal test licensure-gen:test:licensure-test --enable-tests`
3. `pre-commit run -a`
4. `nix build .#checks.x86_64-linux.e2e`
5. `nix flake check`
