# licensure

Check that what a set of Nix packages distributes may be distributed, and
write what a licenses page needs to list.

**Status: not ready yet.**

**It is no guarantee.**
If the check fails, you are most likely in violation of a license.
If the check passes, there is still no guarantee that you are not.
licensure fails loudly wherever it cannot tell, and asks you to decide,
saying why, but it only knows what nixpkgs says and what it can see in the
built closure, and what you and it decide can be wrong.
Have someone who knows the licenses involved read what it writes.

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
- What they are built with directly: those, the `buildInputs` of those, which
  a static build compiles in, what builds them (`nativeBuildInputs`), the
  compiler's runtime libraries and libc, and what the tools that build them
  hand on to whatever they build (`depsTargetTarget` and
  `depsTargetTargetPropagated`).
  The Haskell libraries among the `buildInputs` of a Haskell library are left
  out, because nixpkgs propagates every one the library itself needs, so those
  are only its tests'.
- The boot libraries of GHC that a Haskell package links, which nixpkgs leaves
  out of the package set: GHC's package database says what each is, its
  license and what it depends on, the package databases of Haskell libraries
  which of them those depend on, and Cabal, configured in a distributed
  package's own build environment, which of them its libraries and programs
  depend on, but not its tests and benchmarks.
  Each is a part of its own, read from GHC's source as any other Haskell
  library is, and it links against what GHC hands on to what it builds only
  where GHC's package database says so, such as the runtime system against
  libffi.
- What else can be in their runtime closure: whatever those depend on.
- How each part is used, from the runtime closure and the dynamic loader's own
  search rules (`DT_RPATH`, `DT_RUNPATH`, `$ORIGIN`, the program interpreter),
  followed through every ELF file of the runtime closure:
  - **dynamic**: in the closure, and loaded by the dynamic loader, or holding
    a shared library that a program can load with `dlopen`;
  - **shipped**: in the closure, and neither, or distributed;
  - **static**: linked against by what is distributed, holding a static
    archive, but not in the closure, so compiled in;
  - **embedded**: declared by you, because no walk finds it.

  Packages of the same name and version used the same way are one part, so
  that a package which only copies another's outputs adds nothing.

  What is distributed is the distributed packages and what of `isOurs` is in
  the runtime closure.
  The rest of the closure is handed on as nixpkgs builds it, so what that is
  built from, and the code of others it holds, are left to its licenses.
  A package of ours owes what its own licenses ask, as any other does,
  because others usually contribute to free software under its license.
  One whose whole copyright you hold you can name in `copyrightHeld`, saying
  how you know, and it is then listed only for the code of others it holds.

Wherever this cannot tell, licensure fails and asks you to decide, saying why,
rather than guess:

- a package what is distributed is built with directly that ends up in none
  of it, such as a compiler whose runtime is compiled in, or a build tool that
  puts nothing there: say so with its `use`;
- a package linked against and in the closure without being loaded, which may
  be compiled in or loaded with `dlopen`: say which with its `use`;
- a library needed from outside the loader's search path: say in
  `systemLibraries` that the system provides it.

A wrapper script needs nothing said: what the program it runs loads is in the
runtime closure, where every shared library is held to what is accepted for
what is loaded.

Where licensure's derivation is wrong, say so with a part's `use` too: a
library that only a test suite takes is not used at all.

- Licenses come from `meta.license`, all of which apply, and from a crate's
  `license`, an SPDX expression.
  One that is only a string, or does not say whether it is free, is not known
  to be free.
- Where licenses leave a choice, with OR, licensure takes, of the choices
  accepted for how the part is used, the one that asks least of us,
  preferring one whose notice a license file at the root of its source is
  named for, such as LICENSE-MIT, and of those that ask as much the one listed
  first.
  `obligations.json` says what it chose from.
  A part's `choice` makes another choice, saying why.
  nixpkgs lists the choice of some packages as if all of it applied; say which
  apply with the part's `licenses` then.
- What each license obliges us to is something licensure knows, per license.
  A license it does not know is taken to oblige us to everything.

licensure cannot see what code of other projects a part holds.
For a Haskell package, it reads from its cabal file which foreign files it
compiles or includes: its C, C++, assembly and Cmm sources, the files beside
them, everything under its include directories, and every file of its source
that any of those includes in quotes relative to itself, and so on.
For a Rust crate with a build script, which can compile anything, those are
every file of its source of a kind that is compiled or included.
Its `cSources` must then say whose each of those files is, by path, a path
ending in a slash standing for everything under it, and `./` for every file of
its source, so that a file a later version adds is noticed.
The most specific path that classifies a file decides whose it is, so that
code another project vendors inside a vendored directory can be told apart.
Its `unused` are files a crate's build never compiles, such as those of another
platform, which its `reason` must explain.
For anything else, its `vendored` must say what someone found looking
through its source, and how.
That code is held to what is accepted for how its part is used, and that of a
library whose copyright is held to what is accepted for what is compiled in; that of a
shipped part is handed on with it, so it need only name its licenses.
A part owes its source for the code of others it holds whose licenses ask
for it.

The crates a Rust package that is distributed or ours compiles in, nixpkgs'
or crane's, licensure asks Cargo for, with `cargo metadata` in the
environment the package's own build sets up, so for the platform and the
features it is built with.
Each crate it depends on normally, but for procedural macros and what only
they, build scripts or tests depend on, is a part compiled in, under the
license its Cargo manifest names, with the license files of its vendored
source.
A crate in the source of the Rust package itself, such as one of its
workspace, is part of that package.
rustc compiles its standard library, and the crates std holds, into every
program, which [`nix/known.nix`](nix/known.nix) says for the versions someone
looked at.

Go, Node, Java, PHP, Dart and .NET packages vendor their dependencies in one
fixed-output derivation, which licensure cannot see into, so it refuses any
that is used until you say with a part's `opaque` how those are accounted
for, such as by listing them in `extraParts`; so does a Rust package's
`opaque`, for one Cargo cannot be asked about.

## What it cannot tell, and takes as given

- That a part's own license files carry the notices of every contributor to
  it: a copyright line of a contributor in one of its files, under its own
  license, is not looked for.
  Code of other projects is, wherever someone declared it.
- Which of GCC's runtime libraries a program links, so the code of others in
  any of them is listed.
- That the GCC Runtime Library Exception and the linking exceptions in
  libiberty and glibc's soft-fp cover the runtime libraries shipped beside a
  program as well as those compiled into it, so they ask for a notice and not
  for the source.
- A shared object loaded with `dlopen` whose file name has no `.so` in it,
  which is taken for no shared library, so its package is held only to being
  free if nothing else of it is loaded.
- Anything about a part beyond what nixpkgs says of it and what someone wrote
  in `parts`, `fulfilments` or [`nix/known.nix`](nix/known.nix).

## What licensure knows

Some of what nixpkgs says is wrong or incomplete for the same parts in every
program that has them: GMP's license is a choice that nixpkgs lists as if
both applied, glibc's source holds several license files, many Haskell
libraries compile C, among them GHC's boot libraries and runtime system, and
some build tools put nothing into what they build.
licensure ships what it knows about those in
[`nix/known.nix`](nix/known.nix), so you need not repeat it.
Each entry is about the versions someone looked at, and about the outputs
its reason holds for, so a part of another version, or with other outputs in
the closure, falls back to what nixpkgs says and fails until someone looks
again.
What licensure knows about how a part is used only applies where it cannot
tell otherwise.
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

  policy = {
    # Licenses accepted for what is compiled in. None may ask for the source,
    # unless distributedWithSource says that what is distributed comes with
    # its own source.
    allowedStaticLicenses = [ "MIT" "BSD-3-Clause" ];
    # Licenses accepted, beyond those, for what is loaded or shipped.
    allowedDynamicLicenses = [ "LGPL-2.1-only" ];           # default [ ]
    # Whether what is distributed comes with its own source, such as a
    # program whose source is published, so that what is compiled into it may
    # be under licenses that ask for their source, such as the LGPL, which
    # asks that it can be relinked. Every part of ours then owes its source
    # too.
    distributedWithSource = true;                            # default false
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
    # An obligation licensure derives that does not apply, or one it misses.
    some-library.obligations = { source = false; reason = "..."; };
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
  # How an obligation is fulfilled where licensure cannot tell, by part name.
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
    # A notice given outright.
    bulma.text = ./bulma-LICENSE;
  };                                                        # default { }
};
```

Both stages report every problem at once, including any override,
fulfilment or system library of yours that no longer changes
anything, so that none of them go stale.
Every notice a license asks for must be found or given: a part or vendored
code that owes one and has none is refused, unless you override its
obligations, saying why.
Every part whose source must come along needs someone to say that what
nixpkgs builds it from is all of it.
A license file that is not UTF-8 is refused rather than shown garbled.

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
6. `nix build .#checks.x86_64-linux.e2e-programs .#checks.x86_64-linux.e2e-programs-known`:
   both stages over real programs, from nixpkgs and from their own flakes,
   each as a check of that flake would run it, with its nixpkgs, compared with
   golden files under [`nix/e2e/programs/golden`](nix/e2e/programs/golden).
   What licensure needs to know about the parts of a program on another
   nixpkgs than its own is in that program's file under
   [`nix/e2e/programs/known`](nix/e2e/programs/known), and the second check
   fails on any entry of one that no longer applies.
   licensure only runs inside the nix build; to write the golden files from
   what it built, run:

   ```shell
   nix build .#e2e-programs
   LICENSURE_E2E_RESULTS=result LICENSURE_E2E_GOLDEN=nix/e2e/programs/golden \
     cabal run licensure-e2e-golden -- --golden-reset
   ```

7. `nix flake check`
