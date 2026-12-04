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
- What else can be in their runtime closure: what those are built with, the
  compiler's runtime libraries and libc, and what the tools that build them
  hand on to whatever they build (`depsTargetTarget` and
  `depsTargetTargetPropagated`, such as the libraries GHC links into every
  program).
- How each part is used, from the runtime closure and `readelf`:
  - **dynamic**: in the closure, and loaded by the dynamic loader;
  - **shipped**: in the closure, and not loaded;
  - **static**: linked against, but not in the closure, so compiled in;
  - **embedded**: declared by you, because no walk finds it.

  This needs every file in the `bin` directories of the distributed packages
  to be an ELF executable, because a wrapper script would hide what the
  program it runs loads, unless you say in `scripts` why that is accounted
  for.
  Packages of the same name and version used the same way are one part, so
  that a package which only copies another's outputs adds nothing.

  Where that is wrong, say so with a part's `use`: a library that only a test
  suite takes is not used at all, and one loaded with `dlopen` is dynamic.
- Licenses come from `meta.license`.
- What each license obliges us to is something licensure knows, per license.
  A license it does not know is taken to oblige us to everything.

The one thing that needs a build system's knowledge is which files of a
source are compiled in, so that code vendored from other projects is
accounted for.
For a Haskell library, licensure reads that from its cabal file.

Rust, Go and Node packages vendor their dependencies in one fixed-output
derivation, which licensure cannot see into, so it refuses them until you say
with a part's `opaque` how those are accounted for, such as by listing them in
`extraParts`.

## What licensure knows

Some of what nixpkgs says is wrong or incomplete for the same parts in every
program that has them: GMP's license is a choice that nixpkgs lists as if
both applied, glibc's source holds several license files, and many Haskell
libraries compile C.
licensure ships what it knows about those in
[`nix/known.nix`](nix/known.nix), so you need not repeat it.
Your own entry for a part, in `parts` or in `fulfilments`, replaces the one
licensure knows whole.
To do without it altogether, pass `knownParts = { }` to `obligations` and
`knownFulfilments = { }` to `fulfil`.
`checks.known` runs both stages over a program that has every part named
there, to keep it in step with nixpkgs.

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
    # Where nixpkgs is wrong about its licenses, and why, for whoever reads
    # obligations.json.
    some-c-library = {
      licenses = [ "LGPL-2.1-or-later" ];
      reason = "Its library is LGPL, and its programs, which we do not ship, are GPL.";
    };
    # Whose the C is that a Haskell library compiles.
    my-c-binding.cSources.own = true;
    another-binding.cSources = {
      own = true;
      vendored = [ { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; } ];
    };
    # An obligation licensure derives that does not apply, or one it misses.
    some-library.obligations = { source = false; reason = "..."; };
    # How it is used, where the walk and the dynamic loader cannot tell:
    # static, dynamic, shipped, or none.
    QuickCheck.use = { is = "none"; reason = "Only the tests of aeson take it."; };
    # How the dependencies it vendors where no walk can see are accounted for.
    a-rust-tool.opaque = "Its crates are in extraParts.";
  };                                                        # default { }

  # Files in bin that are not ELF executables, by name, and why what they run
  # is accounted for.
  scripts.myapp = "It runs .myapp-wrapped, which is an ELF executable there too.";  # default { }

  # Libraries that executables need from outside their RUNPATH, by soname,
  # and why.
  systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";  # default { }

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
    some-c-library.licenseFiles = [ "COPYING.LIB" ];
    # Where the notice of code a library vendors is, or that it is among the
    # library's own license files.
    another-binding.vendored.xxHash.noticeFiles = [ "xxhash.h" ];
    yet-another-binding.vendored.libfoo.inPartLicenseFiles = true;
    # A notice given outright.
    bulma.text = ./bulma-LICENSE;
  };                                                        # default { }
};
```

Both stages report every problem at once, including any override,
fulfilment, script or system library of yours that no longer changes
anything, so that none of them go stale.
Every notice a license asks for must be found or given: a part or vendored
code that owes one and has none is refused, unless you override its
obligations, saying why.

## Outputs

`obligations` builds `obligations.json`: every part, how it is used, its
licenses, what it owes, and which of that was decided by hand rather than
derived, with why.
It is there to be read and argued with, and is not yet promised stable.

`fulfil` builds `licenses.json`, the stable format, for a licenses page to
read:

```json
{
  "static":   [<part>],
  "dynamic":  [<part>],
  "shipped":  [<part>],
  "embedded": [<part>]
}
```

with `<part>` being
`{ "name", "version", "licenses", "text", "vendored": [{ "name", "licenses", "text" }], "sources" }`,
by name and then version.
A section can hold one name more than once, with different versions.
A part appears only when it owes something.
A vendored part has no `text` when its notice is among its part's license
files, or when it owes none.
`sources` are the store paths of its source and patches where its license
asks for them, so referring to this file brings them along.

A Haskell program reads it with the `licensure` library's `Licensure` module:
`readLicenses`, and `licensesSection` per `Section`.

## Development

1. `cabal build all`
2. `cabal test licensure-gen:test:licensure-test --enable-tests`
3. `pre-commit run -a`
4. `nix build .#checks.x86_64-linux.e2e`: both stages over small C packages
   built for it.
5. `nix build .#checks.x86_64-linux.self .#checks.x86_64-linux.known`: both
   stages over licensure's own release, and over a program with every part
   [`nix/known.nix`](nix/known.nix) names.
6. `nix flake check`
