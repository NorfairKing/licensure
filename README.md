# licensure

Check that you may distribute, or run as a service, what a set of Nix packages
builds, and write what a licenses page needs to list.

Status: experimental.

licensure is a tool, not legal advice: it tells what the licenses of what
you distribute ask, from what nixpkgs and your entries say of them, and a
pass depends on what is listed under
[What a pass depends on](#what-a-pass-depends-on).
Have what it finds reviewed by someone who can give legal advice.

licensure holds you to what you do, and not to what others did:

- what you make or give, with everything compiled into it or loaded into it,
  must be allowed by the licenses of all of it;
- every copy you hand on, of your own or of others, must come with what its
  license asks of whoever hands it on, such as its notice, its source or what
  was changed in it;
- what others made and you do not give yourself, such as a PostgreSQL that
  your program runs, they combined as they did, so whether they may is theirs
  to answer, and not yours.

## How to use

Add the flake's `overlays.default`, and call `pkgs.licensure.licenses`.
It builds `licenses.json`, which a licenses page reads, and keeps
`obligations.json`, which says why each part owes what it owes, as its
`obligations`.

You say what you do with what you distribute as acts: each act hands on the
runtime closure of the packages it `gives`, or runs that of the NixOS
systems and packages in its `runs` as a service, to the audiences it names in
its `to`.
licensure checks each act as though it were all you distribute, holding it
to what the licenses of its parts ask of handing them on to those audiences,
or of running them for them, and its licenses page lists once every part of
every act that owes something a page can show.

It fails on anything it cannot tell, saying what to declare, on any part that
states no license or whose licenses do not permit what you do with it, and on
any obligation that cannot be met for an audience, naming the act where there
is more than one.
Each of its two stages reports every problem it finds at once, including any
declaration of yours that no longer changes anything for any act, or, of an
act's own, for that act.
What fulfils the obligations is checked only once the first stage passes.

For example, to check what a flake gives its customers as a check, for a C
program of yours that holds no code of others:

<!-- [check:tag ReadmeExample] nix/e2e/default.nix builds this example's -->
<!-- arguments over a program like it, so keep the two in step. -->
```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    licensure.url = "github:NorfairKing/licensure";
  };
  outputs = { nixpkgs, licensure, ... }:
    let
      pkgs = import nixpkgs {
        system = "x86_64-linux";
        overlays = [ licensure.overlays.default ];
      };
      # Your program, from the main.c beside this flake.
      myapp = pkgs.stdenv.mkDerivation {
        pname = "myapp";
        version = "1";
        src = ./.;
        buildPhase = "$CC main.c -o myapp";
        installPhase = "install -D myapp $out/bin/myapp";
        meta.license = pkgs.lib.licenses.mit;
      };
    in
    {
      checks.x86_64-linux.licenses = pkgs.licensure.licenses {
        # Those who receive what you distribute, whom you do not advertise
        # it to, and who do not receive it in a consumer device.
        audiences.customers = { advertising = false; userProduct = false; };
        # What you hand on, and to whom.
        acts.release = {
          gives = [ myapp ];
          to = [ "customers" ];
        };
        # What is yours, and that no one else holds any of its copyright.
        ours = {
          packages = [ "myapp" ];
          copyrightHeld.myapp = "No one else has contributed to it.";
        };
        # What someone found looking through its source.
        parts.myapp.vendored = {
          code = [ ];
          reason = "Its source holds no code of other projects.";
        };
        # How you meet what the licenses of GCC's runtime and glibc ask that no
        # licenses page can show.
        policy.declared = {
          noFurtherRestrictions = "Our terms restrict nothing the licenses of its parts permit.";
          noConflictingObligations = "No patent license or other obligation binds us about any part.";
          runtimeNotices = "myapp shows no copyright notices as it runs.";
          changesLicensed = "Every change made to a part is nixpkgs', under its MIT license.";
          buildScripts = "We publish the flake every part is built from.";
          eligibleCompilation = "nixpkgs' GCC compiles all of it, without any plugin.";
        };
        # import nixpkgs keeps no date of its revision, which some licenses
        # ask for with the changes nixpkgs made.
        modificationDate = nixpkgs.lastModifiedDate;
      };
    };
}
```

`nix build .#checks.x86_64-linux.licenses` then builds `licenses.json`.
Until all of that is said, it fails, listing everything it cannot tell or that
cannot be met, each with what would resolve it, such as:

```
myapp: licensure cannot see what code of other projects it holds, so say in
its vendored what someone found looking through its source, saying how.
```

Once it passes, have a licenses page read the `licenses.json` it builds, and
ship that page with what it refers to.

Every argument, with its default:

```nix
licenses = pkgs.licensure.licenses {
  # Those we give what is distributed, by a name of our choosing, with what
  # else each receives and how it uses what it is given.
  # Each must say advertising and userProduct, which change what licenses
  # ask and which nothing can tell; ourSource defaults to false.
  audiences = {
    customers = {
      ourSource = true;    # receives the source of what is ours
      advertising = false; # we advertise what is distributed to them (required)
      userProduct = false; # receives it in a consumer device, as the GPL 3 says (required)
      # We charge them for what is distributed, or use it in commerce
      # towards them, which some licenses permit only under conditions,
      # such as the Artistic licenses' on charging for what they cover.
      # It defaults to true, so that such a license refuses until you say
      # it is not, rather than passing where it should not.
      commercial = true;
    };
    mirrors = { advertising = false; userProduct = false; commercial = false; };
    visitors = { advertising = false; userProduct = false; };
  };

  # What we do with what is distributed, and for whom, by a name of our
  # choosing: each act either hands on the runtime closure of what it gives,
  # or runs that of what it runs, as a service, to every audience in its to,
  # which must name audiences there are, and at least one.
  # Every audience must be in the to of some act.
  # Each act is walked from what it gives or runs and its own extraRoots
  # alone, and an act or an audience with a key licensure does not read
  # fails.
  acts = {
    release = {
      gives = [ pkgs.myapp ];
      to = [ "customers" ];
      # Packages whose store paths end up in its runtime closure only by
      # being spliced into a script, which no metadata leads to.
      # A library spliced in for a program to load with dlopen is taken to be
      # shipped alone, as nothing it links against names it, so say in its
      # entry that its use is dynamic, so that its license is combined with
      # ours.
      # One with no output in its runtime closure changes nothing, so it
      # fails.
      extraRoots = [ pkgs.coreutils ];                      # default [ ]
      # What holds of a part in this act alone, by its name, with every key
      # that parts takes, but that an extra part's is all said in
      # extraParts.
      # Each key replaces what the entry in parts says of that, for this act,
      # and leaves the rest of it, as that entry does what licensure knows;
      # each applies by its own versions and onlyOutputs.
      # Such as a use of none for a tool that only the build of what this act
      # gives runs, where another act hands the tool on, for which none would
      # be false.
      # An entry, or a key of it, that changes nothing for this act fails,
      # named with the act, whatever other acts hold.
      # Where acts that hold a part say differently what one entry of a
      # licenses page shows of it, such as its licenses, what overrides it or
      # its notice, it fails, as that entry could not show both.
      parts.which.use = {                                  # default { }
        is = "none";
        reason = "Only the build of postgresql runs it, and none of it is shipped.";
      };
    };
    cache = {
      gives = [ pkgs.myapp pkgs.myapp-cli ];
      to = [ "customers" "mirrors" ];
      extraRoots = [ pkgs.coreutils ];
    };
    # What runs as a service its audiences use over a network, without being
    # given it, which owes them only what licenses ask of such use, as the
    # AGPL's §13 and the EUPL do.
    # The service is to offer them its licenses page and the sources it names
    # over the network, which licensure takes to meet what is owed them.
    hosting = {
      runs = {
        # NixOS systems, as nixpkgs.lib.nixosSystem returns them, whose
        # runtime closure is walked from what their configuration says they
        # run and from what NixOS makes of its modules, which licensure takes
        # to be NixOS's own.
        nixos = [ self.nixosConfigurations.server ];       # default [ ]
        # Packages that run besides, or that licensure cannot find in them.
        packages = [ pkgs.myapp-server ];                  # default [ ]
      };
      to = [ "visitors" ];
    };
  };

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

  # How we meet what licenses ask that no licenses page can, and what
  # licenses licensure does not know ask.
  policy = {
    # How we meet what no licenses page can, where a license asks for it.
    # Relinking what is compiled in is met by an audience receiving our
    # source, or by this, and permitting modification and reverse engineering
    # by our own licenses permitting everything, or by this.
    # Replacing a library under the LGPL that a program loads needs nothing,
    # because what nixpkgs builds loads it from a file of its own.
    declared = {
      relinkable = "We give those without our source its object files to relink it with.";
      modificationPermitted = "Our terms permit modifying it for one's own use, and reverse engineering it to debug that.";
      advertisingAcknowledgement = "Our advertising acknowledges it.";
      # The acknowledgement that BSD-4.3TAHOE and RSA-MD ask, worded as each
      # does, in the documentation and other material that comes with what is
      # distributed or mentions it.
      materialsAcknowledgement = "Our documentation acknowledges it as its license words that.";
      installationInformation = "We publish how to install a modified version.";
      # What an exception to a license holds under only on a condition that
      # licensure cannot see: GCC's runtime exception, only where what its
      # runtime is compiled into is compiled by GCC or other GPL-compatible
      # software, and Bison's exception, only where what holds its skeleton
      # is no parser generator that uses it as one.
      eligibleCompilation = "nixpkgs' GCC compiles all of it, without any plugin.";
      notAParserGenerator = "It generates no parsers.";
      # That no terms of ours, nor any technical measure, restrict what the
      # licenses of the GPL family, the MPL, the EUPL, CC-BY 4.0 and the OFL
      # let those who receive what they cover do with it, as they forbid.
      noFurtherRestrictions = "Our terms restrict nothing their licenses permit, and nothing stops anyone running modified versions.";
      # That no patent license, judgment or other obligation of ours
      # conflicts with what the GPL family asks, as they forbid distributing
      # under one.
      noConflictingObligations = "We hold no patent license and are under no obligation about what is distributed.";
      # That, where what is distributed shows copyright notices as it runs or
      # reads commands interactively, it shows those the GPL and the LGPL ask
      # of what is modified or combined with it.
      runtimeNotices = "It shows no copyright notices as it runs, and reads no commands interactively.";
      # That the changes made to a modified part are offered under its
      # license, where it asks that of a modified version, or meet what else
      # it allows, such as the Artistic licenses' renaming.
      changesLicensed = "Every change made to a part is nixpkgs', under its MIT license, which lets it be offered under the part's.";
      # The scripts that control compilation and installation, which the GPL
      # 2 and 3 and the LGPL count as part of the source they ask for.
      buildScripts = "We publish the flake every part is built from, with the revision of nixpkgs it pins.";
      # That the source of what is ours, where Sleepycat's code is compiled or
      # loaded into it, may be redistributed freely under reasonable
      # conditions, which our own licenses permitting everything also meets.
      wholeSourceRedistributable = "Our terms let anyone who receives our source redistribute it.";
      # That a modified version of what Info-ZIP, OpenSSL or the OFL covers,
      # or what OpenSSL's code is combined with, is not named or labelled as
      # the original, by the names its license reserves.
      distinctName = "Nothing we distribute is called OpenSSL, Info-ZIP or by a Reserved Font Name.";
      # That a font under the OFL, or what the Artistic licenses cover, is not
      # sold by itself, nor licensed for a fee of its own, where we charge for
      # what is distributed.
      notSoldAlone = "We charge only for what is ours, and sell nothing else by itself.";
      # That advertising does not use the names that a license reserves, such
      # as BSD-3-Clause's condition 3 or X11's, to endorse or promote what
      # is distributed without permission, where it is advertised.
      noEndorsement = "Our advertising names none of their authors.";
    };                                                      # default { }
    # What licenses licensure does not know ask, where you read them: a
    # notice, or nothing, which also says they restrict nothing further.
    # One not declared permits nothing, such as one nixpkgs calls unfree, so a
    # part under it is refused, and what is ours under it is offered under no
    # license.
    # A license with an exception that the exception's text is not about,
    # such as "MIT WITH GCC-exception-3.1", is one licensure does not know.
    licenseTerms."LicenseRef-Rich-Salz" = {
      asks = "notice";
      reason = "It only asks that its copyright notice be kept.";
    };                                                      # default { }
  };                                                        # default { }

  # What licensure cannot know, or knows wrong, about a part, by its name.
  # Every key is optional, and one it does not know fails.
  # Each key replaces what licensure knows of that, and leaves the rest of it.
  # Every declaration but a notice says why in its reason, for whoever reads
  # obligations.json; a notice may.
  parts = {
    some-c-library = {
      # The versions and outputs the entry is about, if not all; it applies
      # only where no other output of the part is in the runtime closure, of
      # any package of its name and version found used the same way.
      versions = [ "1.2.3" ];                               # default: all
      onlyOutputs = [ "lib" ];                              # default: all
      # Where nixpkgs is wrong about its licenses, such as for code that carries
      # the notice of MPL 2.0's Exhibit B, which nixpkgs calls MPL-2.0, and
      # which is MPL-2.0-no-copyleft-exception.
      licenses = {
        are = [ "LGPL-2.1-or-later" ];
        reason = "Its library is LGPL, and its programs, which we do not ship, are GPL.";
      };
      # Which license files make its notice, by their paths inside its source.
      # Where there is a choice at its root, files lists those that do and
      # excludedFiles those about nothing distributed.
      # A file below the root counts only where files names it.
      # Or its notice outright, as text, where its source holds none.
      notice = {
        files = [ "COPYING.LIB" ];
        excludedFiles = [ "COPYING" ];
        reason = "COPYING is the license of its programs, which are not shipped.";
      };
      # Its source, where that is not what nixpkgs builds it from.
      # Without this, its source is what nixpkgs builds it from, its src, its
      # patches and any other file its derivation names as a path, because
      # nixpkgs bootstraps itself from source.
      # Where its build edits its source without a patch, such as a hook that
      # substitutes in a file, one that takes a revision of a cabal file, or the
      # build of a Rust package editing a crate it vendors, licensure lists with
      # them the record of its changes, whose diffs show those edits, and fails
      # where they cannot, such as for a binary file, until paths gives its
      # source.
      # An extra part has no src licensure can see, so it needs paths where its
      # source is owed.
      # The scripts that build it are owed besides, where its licenses count
      # them as part of its source, as policy.declared.buildScripts.
      sources = {
        paths = [ ./vendor/libfoo-1.2.tar.gz ];
        reason = "Its build unpacks this tarball, which it names as no src or patch.";
      };
      # What code of other projects it holds, how that was found, and where
      # the notice of each is: noticeFiles, licenseFiles, spdxTexts, texts,
      # or inPartLicenseFiles, that it is among the part's own license files.
      # Its files, where given, by path, one ending in a slash being
      # everything under it, make it modified only where they were changed,
      # and not wherever the part was; licensure cannot check that they are
      # there, so name them as its source does.
      vendored = {
        code = [ { name = "zlib"; licenses = [ "Zlib" ]; files = [ "third_party/zlib/" ]; noticeFiles = [ "third_party/zlib/zlib.h" ]; } ];
        reason = "Its third_party holds a copy of zlib, and nothing else of others.";
      };
    };
    # Who wrote each foreign file that a Haskell package or a crate compiles or
    # includes, by path.
    # licensure finds those files from the cabal file of the directory that a
    # Haskell package's build builds; where that holds no cabal file, or one
    # it cannot parse, these are taken to be all it compiles.
    # A path ending in a slash covers everything under it, and ./ covers every
    # file.
    # A path inside a source, here or anywhere else, may be neither absolute
    # nor go up with .., and licensure refuses one that does.
    # Code of others it holds takes the notice keys of vendored.
    my-c-binding.cSources = {
      own = [ "cbits/" ];
      vendored = [ { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash/" ]; noticeFiles = [ "xxHash/xxhash.h" ]; } ];
      unused = [ "xxHash/tests/" ];
      reason = "Its tests are never compiled.";
    };
    # A notice given outright.
    a-tool.notice.text = ./a-tool-LICENSE;
    # An obligation licensure derives that does not apply: notice; source,
    # with the build scripts that are part of it; or networkSource, that those
    # an act runs it for never interact with it over a network, so that
    # nothing is owed them for it, such as its source, though its licenses
    # must still permit running it.
    some-tool.obligations = { networkSource = false; reason = "Only our machines run it."; };
    # How it is used, where the walk and the dynamic loader cannot tell:
    # static, dynamic, shipped or none.
    # Say none, for example, for a library that only an unshipped output of a
    # program of others links against, which licensure otherwise takes to be
    # compiled into what is shipped of it.
    # licensure refuses none for a part whose outputs are in the runtime
    # closure, as a copy of it is handed on or run all the same.
    # Say dynamic for a library a program loads with dlopen.
    # Say static or none for a crate that only build scripts depend on and
    # whose source holds C or other foreign files, which licensure asks about,
    # because only the build script knows whether it compiles them in, as
    # openssl-sys does with openssl-src, or only runs it, as with cc.
    QuickCheck.use = { is = "none"; reason = "Only the tests of aeson take it."; };
    # In which form it is in what is distributed, where what its outputs hold
    # does not tell: source, object or both.
    # Some clauses bind copies in one form only, such as the GPL's asking for
    # the source of object code, or zlib's asking for its notice in copies of
    # its source.
    # licensure takes what is compiled in to be object code.
    # What is loaded is object code, or both where its outputs also hold
    # scripts.
    # What is shipped is object code where its outputs in the runtime closure
    # hold ELF files, static archives or bytecode, both where they hold scripts
    # as well, and source where they hold neither.
    # What is embedded or served is both.
    # What is shipped only compiled into a program of others is object code.
    some-python-tool.form = { is = "object"; reason = "Only the bytecode compiled from its scripts is shipped."; };
    # How the dependencies it vendors where no walk can see are accounted for.
    a-rust-tool.opaque = "Its crates are listed in extraParts.";
    # Which choice its licenses leave it is used under, where licensure would
    # take another.
    some-crate.choice = { are = [ "Apache-2.0" ]; reason = "We take it under Apache-2.0."; };
  };                                                        # default { }

  # Parts no walk finds, such as a web asset fetched with fetchurl, by name,
  # with its notice, sources, form and obligations as for parts, which is all
  # its entry in parts may say of it besides its versions; one that is
  # shipped, embedded or served is taken to be in both forms.
  # Every act holds every extra part, used as its use says: static, dynamic,
  # shipped, embedded, for what is compiled in, or served, for what is
  # compiled in and sent to those an act runs it for, such as a web asset
  # their browsers run.
  # An act that runs a service gives those it is for copies of what it
  # serves them, but not of what is embedded; an act that gives copies gives
  # both alike.
  # A store path named for one, by its name and version, or for an output of
  # it, is taken to be it, as for a part spliced into another that no package
  # of nixpkgs is, such as nix-manual in nix.
  extraParts.bulma = {
    version = "1.0.4";
    licenses = [ "MIT" ];
    use = "served";
    notice.text = ./bulma-LICENSE;
  };                                                        # default { }

  # Libraries the system provides from outside the dynamic loader's search
  # path, by soname, each with why.
  systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";  # default { }

  # The date by which every change to a part was made before it was built,
  # which some licenses ask for with its changes.
  # Give it as YYYY-MM-DD or as a flake's lastModifiedDate, such as
  # nixpkgs.lastModifiedDate.
  # By default it is the date of the nixpkgs revision that nixpkgs' flake
  # records in its lib.
  # Give it where you import nixpkgs some other way, or where you change parts
  # yourself.
  # It is never the time of the build, which would make it irreproducible.
  modificationDate = "2026-12-08";              # default: nixpkgs' revision

  # What licensure knows about parts many users distribute; replace it only
  # to check licensure itself.
  known = import "${licensure}/nix/known.nix";               # default
};
```

`licenses.json` looks like this:

<!-- [check:ref LicensesFormat] -->
```json
{
  "static":   [<part>],
  "dynamic":  [<part>],
  "shipped":  [<part>],
  "embedded": [<part>],
  "served":   [<part>]
}
```

with `<part>` being
`{ "name", "version", "licenses", "text", "vendored": [{ "name", "licenses", "text" }], "sources", "changes" }`.
A `text` is left out where licensure has no notice to show, and `sources`
where there are none.
It lists only the parts that owe some audience their notice, their source,
the notice of code of others they hold, or something of how they were
changed.
A part that owes none of these, such as one under CC0, or one whose notice
an override waives and whose source is not owed, is not listed.

A part has `changes` only where it was modified and its licenses, or those of
the code of others it holds, ask anything of that, which is then the notice
that it was modified, holding only what they ask:
`{ "date", "files", "diff", "summary" }`.

- `date`: the date by which every change was made, `modificationDate`, for
  the GPL, the LGPL, the EUPL and the Artistic License 1.0.
- `files`: the files that were changed, by their path inside its source, or
  for a script edited after it was built, inside the output that holds it, for
  version 2 of the GPL and the LGPL, and Apache 2.0.
- `diff`: how they were changed, a unified diff of each, for the Artistic
  Licenses, with the hashes of store paths in it replaced by e's.
  licensure fails where a diff cannot show how a file changed, such as for a
  binary file.
- `summary`: the names of the patches applied and the files edited without a
  patch, for the PSF license and Henry Spencer's later one.
  Where its own patch phase replaces stdenv's, which can edit files between
  applying patches, nothing tells the two apart, so it names every file
  changed instead.

Where they ask only that a modified part is marked as such, as zlib, libpng 2.0,
bzip2, Info-ZIP and CC-BY 4.0 do, `changes` is `{}`.

Refer to `licenses.json` from what you distribute, so that the sources it
names come along.
A Haskell program reads it with `Licensure.readLicenses` from the `licensure`
library.

A part counts as modified where the source it is built from differs from its
src as unpacked: licensure unpacks the src of every package that can be a part,
runs its unpack and patch phases in its own build environment as stdenv would,
with the setup hooks of what builds it, without building it, and compares the
two file by file, by their contents and by whether they can be executed.
A package can be a part where it is found as code, as a library that a build
tool links against, as what a compiler links into what it builds, such as
libc, or where an override says it is used.
A build tool whose store path ends up in the runtime closure some other way,
such as spliced into a script, has no record of its changes, so licensure
fails on it, naming it, until its package is in the `extraRoots` of the act
that gives it, or the `runs.packages` of the act that runs it, which walks it
as code.
Wherever the walk reaches a package licensure knows splices others into
itself, it walks those as code too, such as the components of Nix that
nixpkgs' nix gathers into its outputs, and the busybox that the store library
of every version of Nix takes as the shell of its build sandbox, so a program
that links against the libraries of Nix needs no extra roots for it.
licensure finds that busybox in the nixpkgs it is built with, or in that of a
NixOS system an act runs; a Nix built with any other nixpkgs needs it in the
act's `extraRoots`.
Of a NixOS system an act runs, licensure walks as code those it knows a
system can hold so, such as the ed that GNU patch, one of NixOS's core
packages, splices into itself, and the components of the Nix it is
configured with.
The code of others a part holds counts as modified where a changed file is
under the paths that its cSources, or the files of its vendored code, give it.
Where neither gives paths, it counts as modified wherever the part is.
A crate that a Rust package vendors counts as modified where the copy of it
that the package's build compiles, which nixpkgs' cargoSetupHook makes at the
top of the build, differs from the crate as vendored by the time the build
phase starts, so with what the patch phase edits in it.
licensure knows how a vendored crate was changed only where the build
compiles it from that copy, of a cargoDeps that is a directory, as nixpkgs'
fetchCargoVendor and importCargoLock make, or from the store, where no build
can edit it, as with crane.
licensure fails on a Rust package that compiles any other vendored crate,
such as one unpacked from a cargoDeps tarball, as nixpkgs' fetchCargoTarball
made, or from a copy its build makes of its own, until it vendors its crates
in a directory or its opaque says how its crates are accounted for.
Other edits made after the patch phase, such as in preConfigure, are not
seen, but for those to the scripts it installs: a script it installs that
names a path in the Nix store, as the fixup phase makes every interpreter
line, counts as modified as well, listed by where it is installed, such as
`$out/bin/hello`, with a diff that adds it as it is installed, because what
it was before is not kept.

`obligations.json`, the `obligations` of what `pkgs.licensure.licenses`
builds, says why each part owes what it owes, for whoever reviews it:

<!-- [check:ref ObligationsFormat] -->
```json
{
  "parts": [<owed>]
}
```

with `<owed>` being
`{ "name", "version", "use", "form", "licenses", "laterVersions", "chosenFrom", "source", "sources", "owedTo", "changes", "vendored": [{ "name", "licenses", "laterVersions", "owedTo" }], "overridden": [{ "what", "reason" }], "acts" }`.

- `use`: how it ends up in what is distributed, as the keys of
  `licenses.json` name it.
- `form`: in which form it is in what is distributed: `source`, `object` or
  `both`.
- `licenses`: the licenses it is used under, all of which apply.
- `laterVersions`: the later versions of its licenses whose obligations it
  owes, where the whole it is part of may be offered only under them, such as
  `["GPL-3.0-only"]` for code under the GPL 2 or later combined with code
  under Apache 2.0, which the GPL 2 does not permit.
- `chosenFrom`: where its licenses leave a choice, the expression that
  `licenses` was chosen from, such as `{ "or": ["Unlicense", "MIT"] }`.
- `source`: the store path its license files are in.
- `sources`: its source and the patches applied to it.
- `owedTo`: what it obliges whoever distributes it to, by the name of each
  audience that is owed anything, such as `notice` or `source`.
- `changes`: the records of how its source was changed before it was built,
  of those that list a file changed.
- `vendored`: the code of other projects it compiles in, with the later
  versions of its licenses whose obligations it owes, as for the part, and
  what each owes.
- `overridden`: what an entry decided rather than licensure derived, with the
  entry's reason where it gives one.
- `acts`: the names of the acts that list it, whose own entries say how
  what it owes is met.

A part's `name`, `version`, `use`, `form` and `licenses`, the `name` and
`licenses` of each code it vendors, and the `what` of each override are always
there; every other key is left out where it is empty or unknown.

## Wholes

Some licenses ask something of the whole their code is part of: that it is
offered under them, as the GPL does, that it can be relinked with a modified
version of their code, or that its terms permit modifying it, as the LGPL
does.
licensure takes what an act gives, and what is ours, with everything compiled
into it or loaded into it, for the one whole that we make.
A program of others that an act does not give itself, but that is in the
runtime closure, with what is compiled into it or loaded into it, its authors
and nixpkgs made, so licensure does not check whether its parts may be
combined; it holds each copy of them that we hand on to what its license asks
of a copy.

- What a program of others compiles in is a library it links against that is
  not in the runtime closure and holds a static archive.
  It is listed as shipped, in object form, because we hand on a copy of it
  inside that program.
  Where only an output of a package that is not shipped links against it, it
  is taken to be compiled in all the same, and its `use` can say it is not.
- A package built with rustc is taken to link against the rustc that holds
  Rust's standard library, which rustc links statically into what it builds.
- A library under the LGPL that our program loads can be replaced with a
  modified version of it, because what nixpkgs builds loads it from a file of
  its own, so that is not owed.
- Where a license of a part in the whole asks for the source of the whole,
  as the GPL, the AGPL, the EUPL and Sleepycat do, every other part of others
  in it owes its source too, as `source-in-whole` and that license in its
  `owedTo`, so that the licenses page lists its sources.
  That leaves out a part that is only in source form towards those given
  copies, and what the GPL calls System Libraries, which licensure takes to
  be the runtime of GCC and the boot libraries of GHC; the C library owes its
  source under its own license.
  The LGPL asks for no more of the whole than what relinking needs.
- A part under a license that lets it be used under later versions, such as
  the GPL 2 or later, owes what its own version asks where the whole may be
  offered under that version.
  Where the other licenses in the whole permit only a later one, as Apache
  2.0 permits the GPL 3 and not the GPL 2, it owes what that later version
  asks, such as the GPL 3's installation information for a consumer product,
  and `obligations.json` lists that version in its `laterVersions`, or in
  those of the code of others a part holds.

## What a pass depends on

licensure tells what is owed, and builds the page that shows it, from what
nixpkgs builds; whether it is given is up to how you distribute.

- The audiences in the `to` of each act must be everyone the act gives to:
  licensure cannot see who downloads what you push or publish, so it holds
  each act only to the audiences you name.
- What you distribute is to carry the licenses page and the sources it names,
  which come along where you distribute the Nix closure that refers to it.
  A binary copied out of it, a download or an image without those store
  paths does not carry them, and then a license that asks for the source to
  come along, as the GPL 2's §3(a) does, is not met.
- What nixpkgs builds a part from, its src, its patches and any other file
  its derivation names as a path, with the records of what its build edits
  without a patch, is taken to be all of its source, with no entry saying
  so: nixpkgs bootstraps itself from source, so what it builds a part from is
  its complete source.
- What an act `runs` is to offer everyone who uses it over a network the
  licenses page and the sources it names, such as through a link that the
  service shows them: licensure takes a notice or a source owed to them to
  be given by that page, but cannot see whether the service offers it, and
  without it the AGPL's §13 is not met.
- A library a program loads is taken to be replaceable, as the LGPL asks,
  because nixpkgs installs it as a file of its own, which LD_LIBRARY_PATH
  replaces where the program finds it through its DT_RUNPATH, and a rebuild
  with the published flake replaces otherwise.
  That does not hold for a setuid program, which ignores LD_LIBRARY_PATH,
  and the LGPL 2.0, unlike 2.1 and 3, names no shared library mechanism.
- Every declaration is to be true of what it is about: licensure cannot tell
  whether it is.

## What licensure does not check

licensure checks what licenses ask of whoever copies, modifies, combines or
distributes what they cover, and of their advertising.
It does not check:

- what licenses say of patents beyond what they ask of a distributor, such as
  Apache 2.0's §3, MPL 2.0's §5.2 or Artistic 2.0's §14, which end a license
  for whoever sues over a patent;
- that a license grants no trademark, as Apache 2.0's §6 or MPL 2.0's §2.3
  say, which leaves trademark law to apply;
- what a licensor may ask later, such as CC-BY 4.0's §3(a)(3), which asks
  that an attribution be removed where the licensor asks;
- terms a notice adds to its license, such as additional terms under §7 of
  the GPL 3, beyond showing that notice;
- what is compiled into a program of others by what builds it rather than
  from what it links against, such as the boot libraries of GHC in a Haskell
  program of others, or the runtime of its compiler, which it does check of
  what is ours and of what an act gives itself, besides Rust's standard
  library, which it takes to be linked against;
- whether the authors of a program of others may combine it with what it
  compiles in or loads, which is theirs to answer, nor, where its license
  asks for the source of all of it, as the GPL does, the source of what it
  compiles in under a license that does not ask for its own;
- that those an act runs something for use all of it over a network:
  licensure takes every audience in its to to do so, unless a part's entry
  says they never interact with it;
- that a package an act only runs holds no code of others under a network
  clause, including what a build tool puts into it unseen: licensure asks no
  one to look there, as it does for what an act gives;
- that what NixOS makes of its modules holds no code of others: licensure
  takes what fetches nothing, itself or as what it is built directly with,
  and says no license, to be NixOS's own, as it takes files of the
  configuration or of NixOS named by path to be.

It takes the licenses nixpkgs or an entry gives a part to be all of them, so
code that carries a notice its license names nowhere, such as MPL 2.0's
Exhibit B, is held to its license only once an entry says so.

## Development

Each promise this README makes, of what licensure refuses, owes, lists or
shows, is to have tests that say it in their descriptions and are written from
this README and the texts of the licenses, rather than from how licensure
works out the answer.
They cover the side a false pass would hide: what licensure must refuse, and
what it must owe or show.
Most are in the test suite of `licensure-gen`, and those only a build can
show are failures or results in `nix/e2e`.
A change that makes a new promise here adds tests of it.

The repository holds three packages, each with a `-gen` package beside it
that holds its generators and its test suite:

- `licensure` checks what is owed and whether it is paid, in the two stages,
  `obligations.json` and `licenses.json`, each one derivation per call.
- `licensure-records` writes the records of how nixpkgs changes what it
  builds, in derivations of each package, and lays out what licensure reads
  of a GHC and of a Rust package.
- `licensure-store` unpacks the sources both stages read, one derivation per
  source and one per source and the files a fulfilment names in it, and scans
  each package output that can be a part, one derivation per output.

`licensure-records` and `licensure-store` depend on nothing of `licensure`,
so a change to how `licensure` checks builds none of their derivations, of
which a large build has thousands, again.
`licensure` reads what they write, and uses the library of `licensure-store`
to scan the rest of the runtime closure, and to read its scans.
