# The one builder to call: what we do with what is distributed and for whom,
# what is ours, and what licensure cannot know about each part, in one place.
# It builds licenses.json, for a licenses page to read, fulfilling the
# obligations.json that its first stage writes, which it keeps as its
# obligations for whoever reviews why each part owes what it owes.
# Where nothing lists what we do, so that we must owe nothing for it,
# pkgs.licensure.checkOwesNothing, of nix/owes-nothing.nix, checks that instead.
#
# licensure is a tool, not legal advice, so have what it finds reviewed by
# someone who can give legal advice.
# It holds us to what we do, and not to what others did:
# - what we make, with everything compiled or loaded into it, must be
#   allowed by the licenses of all of it;
# - every copy we hand on, of our own or of others, must come with what its
#   license asks of whoever hands it on, such as its notice, its source or
#   what was changed in it;
# - what others made, such as a PostgreSQL that our program runs, they
#   combined with what it compiles in or loads as they did, whether we give
#   it or not, so whether they may is theirs to answer, and what only it
#   compiles in or loads is handed on beside it rather than combined with
#   what we make.
#
# Each act is checked as though it were all we distribute.
# The build fails on anything licensure cannot tell, saying what to declare,
# on any part that states no license or whose licenses do not permit what we
# do with it, and on any obligation that cannot be met for an audience, such
# as a source owed that no one says where to fetch from.
# Each stage reports every problem it finds at once, including any
# declaration or setting that no longer changes anything, and the second
# stage checks what fulfils the obligations only once the first passes.
#
# A pass depends on what licensure cannot see:
# - the to of each act names everyone it gives to, because licensure cannot
#   see who downloads what we push or publish;
# - what we distribute carries licenses.json, or a licenses page made from it,
#   which points at where the source of each part that owes it can be
#   fetched, rather than carrying that source, so that what carries the page
#   does not carry the sources too;
# - every place a licenses page points at for a source offers it for as long
#   as the part's licenses ask, as the GPL 3's §6(d) asks of a server another
#   runs, which licensure takes to make the source available;
# - what nixpkgs builds a part from, its src, its patches and any other file
#   its derivation names as a path, is all of its source, because nixpkgs
#   bootstraps itself from source;
# - what an act runs offers everyone who uses it over a network its licenses
#   page, and through it the sources it points at, such as through a link the
#   service shows, without which the AGPL's §13 is not met;
# - a library a program loads can be replaced, as the LGPL asks, because
#   nixpkgs installs it as a file of its own, which LD_LIBRARY_PATH or a
#   rebuild replaces, though not for a setuid program, which ignores
#   LD_LIBRARY_PATH, and the LGPL 2.0, unlike 2.1 and 3, names no shared
#   library mechanism;
# - what an act whose handsOn is given leaves its audiences to fetch from
#   elsewhere is there for them as nixpkgs builds it, and its gives and ours
#   name everything else of its runtime closure, including every package we
#   build or change, because licensure takes the rest to be fetched so;
# - nothing distributed is compiled with a plugin, or another tool, that is
#   not GPL-compatible, whether nixpkgs, an overlay of yours or the flags you
#   build with adds it, such as a GCC plugin passed in NIX_CFLAGS_COMPILE,
#   which licensure cannot see: you are to state otherwise where one is;
# - each extra part is unmodified, as its project released it, which licensure
#   cannot see and does not ask about;
# - the nixpkgs given with a revision, or whose flake records one, is that
#   revision as published, unpatched, as licensure takes the derivations it
#   makes to be nixpkgs' own;
# - every declaration, and every fact the policy states or leaves to its
#   default, is true of what it is about.
#
# licensure does not check:
# - what licenses say of patents beyond what they ask of a distributor, such
#   as the patent termination of Apache 2.0's §3, MPL 2.0's §5.2 or Artistic
#   2.0's §14;
# - that a license grants no trademark, as Apache 2.0's §6 or MPL 2.0's §2.3
#   say, which leaves trademark law to apply;
# - what a licensor may ask later, such as CC-BY 4.0's §3(a)(3), which asks
#   that an attribution be removed where the licensor asks;
# - terms a notice adds to its license, such as additional terms under §7 of
#   the GPL 3, beyond showing that notice;
# - what the build of a program of others compiles into it besides what it
#   links against, such as GHC's boot libraries or its compiler's runtime,
#   which it does check of what is ours and of what an act gives;
# - whether the authors of a program of others may combine it with what it
#   compiles in or loads, nor, where its license asks for the source of all
#   of it, the source of what it compiles in under a license that does not;
# - that those an act runs something for use all of it over a network,
#   unless a part's entry says they never interact with it;
# - that a package an act only runs holds no code of others under a network
#   clause, including what a build tool puts into it unseen;
# - what code of others a part holds that an act whose handsOn is given
#   leaves its audiences to fetch from elsewhere, where no entry says, though
#   what is ours loads it, and so combines with it;
# - that what NixOS makes of its modules holds no code of others: licensure
#   takes what fetches nothing and says no license to be NixOS's own;
# - that what we hand on under a license that asks for its source to come
#   along with it, or for a written offer of that source from us, as the GPL
#   2's §3(a) and §3(b) do, comes so, which a licenses page that points at
#   another's copy of the source does not do.
# It takes the licenses nixpkgs or an entry gives a part to be all of them,
# so code that carries a notice its license names nowhere, such as MPL 2.0's
# Exhibit B, is held to that license only once an entry says so.
{ obligations, fulfil, entries }:
{
  # What we do with what is distributed, and for whom, by a name of our
  # choosing.
  # An act hands on the runtime closure of the packages in its gives, or runs
  # what its runs names as a service, to every audience in its to, of which
  # there must be at least one.
  # Its runs takes nixos, NixOS systems as nixpkgs.lib.nixosSystem returns
  # them, walked from what their configuration runs and from what NixOS makes
  # of its modules, and packages, which run besides them or which licensure
  # cannot find in them.
  # A service owes those it is run for only what licenses ask of use over a
  # network, as the AGPL's §13 and the EUPL do.
  # Each act is walked from what it gives or runs and its own extraRoots
  # alone.
  # Its extraRoots names packages whose store paths end up in its runtime
  # closure only by being spliced in, such as into a script, which no
  # metadata leads to, and one with no output in that closure fails, because
  # it changes nothing.
  # A tool spliced in that way has no record of its changes, so licensure
  # fails on it until it is in the extraRoots of the act that gives it, or in
  # the runs.packages of the act that runs it.
  # A library spliced in for a program to load with dlopen is taken to be
  # shipped alone, as nothing that links names it, so its entry is to say its
  # use is dynamic, for its license to be combined with ours.
  # Its handsOn says what of that runtime closure it hands on itself: all of
  # it, as closure, which it says unless it says otherwise, or, as given, only
  # the outputs of what it gives and of what is ours, with what is compiled
  # into them, where its audiences fetch the rest from elsewhere, such as from
  # the binary cache of nixpkgs, which a binary cache of ours that takes that
  # one as its upstream does not hold.
  # Such an act owes nothing for handing on what its audiences fetch so, so
  # licensure asks nothing of it, and takes a store path that no package
  # outputs to be fetched so too, so what is spliced in needs to be in its
  # extraRoots only where it is ours or what is ours loads it.
  # What is ours loads or links against is still combined with what is ours,
  # and owes what its licenses ask of that and of the whole it is part of, such
  # as that whole being offered under them, with its source.
  # What its audiences fetch and nothing of ours loads is in neither stage's
  # output, and what something of ours loads is in obligations.json, for
  # whoever reviews it, but on a licenses page only where it owes its source
  # as part of such a whole, as nothing else of it is owed to be shown.
  # Its parts says what holds of a part in this act alone, as the parts
  # argument does, each key replacing that key of the entry there.
  # That is for what is true of one act and false of another, such as a use
  # of none for a tool that only the build of what this act gives runs, where
  # another act hands the tool on.
  # An entry, or a key of it, that changes nothing for its act fails.
  # Where acts say differently what one entry of a licenses page shows of a
  # part, such as its licenses or its notice, the build fails, because that
  # entry could not show both.
  acts
  # Those an act gives what it gives to, by a name of our choosing, each with
  # what else it receives and how it uses what it is given:
  # - ourSource: whether it receives the source of what is ours, which lets
  #   what is compiled in with it be relinked and the whole be offered under a
  #   license that asks for that;
  # - advertising: whether we advertise what is distributed to it;
  # - userProduct: whether it receives what is distributed in a consumer
  #   device, as the GPL 3 calls a User Product;
  # - commercial: whether we charge it for what is distributed, or use that in
  #   commerce towards it, which some licenses, such as the Artistic licenses,
  #   permit only under conditions.
  # Each must say advertising and userProduct, because they change what
  # licenses ask and nothing can tell them.
  # Every audience must be in the to of some act.
, audiences
  # What is ours:
  # - packages: the packages we build, as a predicate on names, or a list of
  #   names, of such predicates, and of derivations, each of which stands for
  #   every package of its name, and which strings of a NixOS system an act
  #   runs can name, so that what they are built with and compile in is ours
  #   to account for;
  # - copyrightHeld: packages whose whole copyright we hold, each with how we
  #   know, so that their own licenses do not bind us;
  # - paths: files of our own in the runtime closure that no package outputs.
, ours ? { }
  # What licenses ask that no licenses page can meet, and what licenses
  # licensure does not know ask.
  # [check:ref PolicySettings]
  # Some licenses ask for what only you can know, such as that your terms add
  # no restrictions to theirs.
  # Each such fact is a setting of the policy, below, whose name states it
  # about us, so that true means it is so and false that it is not.
  # Where a license asks for one, licensure:
  # - refuses what is under that license if the setting says the license is
  #   not met, wherever licensure itself would take it to be met, as you see
  #   what licensure cannot;
  # - takes it to be met if licensure can tell that itself, as it can of the
  #   two settings that say so below, or if the setting says it is met;
  # - otherwise takes the setting's default, where it has one, says so as it
  #   builds, and records it in obligations.json under metByDefault;
  # - otherwise fails, naming the setting to state.
  # A setting that says a license is met where nothing owed asks about it, or
  # where something else meets it, fails as one that can go.
  # The settings, each with the value that meets what the licenses ask:
  # - publishesBuildScripts: whether we publish, with the source of what we
  #   distribute, the scripts that control its compilation and installation,
  #   such as the flake it is built from, as the GPL and LGPL ask of object
  #   code; met by true, which is the default.
  # - imposesFurtherRestrictions: whether our terms, or a technical measure
  #   such as a locked bootloader, restrict what the licenses of the parts let
  #   those who receive them do, which copyleft licenses forbid; met by false,
  #   which is the default.
  # - isBoundByConflictingObligations: whether a patent license, a court
  #   order or another obligation binds us in a way that conflicts with what
  #   the licenses of the parts ask, or limits the rights they give, which the
  #   GPL's §7 and §12 and the LGPL's §11 forbid; met by false, which is the
  #   default.
  # - showsRuntimeNotices: which copyright notices what is ours shows as it
  #   runs, where the GPL and LGPL ask that a program that shows any, or reads
  #   commands interactively, shows theirs among them:
  #   - noneAndNotInteractive: it shows no copyright notice and reads no
  #     commands interactively; this is the default;
  #   - includingThoseLicensesAsk: it shows notices, or reads commands
  #     interactively, and shows those the licenses of its parts ask for;
  #   - omittingThoseLicensesAsk: it shows notices, or reads commands
  #     interactively, without those, which does not meet them.
  # - isCompiledByGplCompatibleSoftware: whether what is distributed is
  #   compiled by GCC or other GPL-compatible software alone, without a plugin
  #   that is not, as GCC's runtime library exception asks; met by true, with
  #   no default.
  #   licensure tells this itself of each package it hands on whose code is in
  #   a binary, where the C compiler, GHC and rustc of its build are under
  #   licenses licensure knows to be GPL-compatible, every other tool its
  #   build is given is under licenses licensure knows, and it is built from
  #   source: as its meta.sourceProvenance says, or, where that says nothing,
  #   as nixpkgs' own expressions are.
  #   It cannot tell it of an extra part that is compiled in or loaded, nor of
  #   a file of ours.paths that holds object code, nor of a binary whose build
  #   has no compiler.
  #   Say it of a part in its entry, as parts.<name> takes it, or of all that
  #   no entry says it of here.
  # - offersChangesUnderPartLicenses: whether we offer every change made to a
  #   part under its license, as copyleft licenses ask of a modified version;
  #   met by true, with no default.
  #   licensure tells this itself of a part whose derivation is exactly the one
  #   nixpkgs' own expression makes, at a revision of nixpkgs it knows,
  #   because nixpkgs offers its changes under MIT, which lets them be offered
  #   under any license, and the patches it fetches are its upstream's.
  #   It cannot tell it of a part an overlay changed or made, whether by a
  #   patch, a hook or another source, nor of one of a nixpkgs with no
  #   revision given, such as one patched with applyPatches.
  #   Say it of a part in its entry, as parts.<name> takes it, or of all that
  #   no entry says it of here.
  # - distributesParserGenerator: whether what we distribute is a parser
  #   generator that uses Bison's skeleton as one, where Bison's exception
  #   does not hold; met by false, with no default.
  # - permitsModifyingOurs: whether our terms let those we distribute to
  #   modify what is ours for their own use, and reverse engineer it to debug
  #   that, as the LGPL asks; met by true, with no default, and needed only
  #   where what is ours is not under licenses that permit everything.
  # - permitsRedistributingOurSource: whether our terms let the source of
  #   what is ours be redistributed freely, under reasonable conditions, as
  #   Sleepycat's license asks; met by true, with no default, and needed only
  #   as permitsModifyingOurs is.
  # - givesObjectFiles: whether we give those an act gives to without our
  #   source our object files, so that they can relink what is ours with a
  #   modified version of what is compiled into it, as the LGPL asks; met by
  #   true, with no default, and needed only for an audience whose ourSource
  #   is not true.
  # - acknowledgesInAdvertising: whether our advertising acknowledges what it
  #   mentions as licenses with an advertising clause ask; met by true, with
  #   no default.
  # - acknowledgesInMaterials: whether the documentation and other material
  #   that comes with what we distribute acknowledges its parts as their
  #   licenses ask; met by true, with no default.
  # - endorsesWithReservedNames: whether we use the names the licenses of
  #   parts reserve to endorse or promote what holds them; met by false, with
  #   no default.
  # - givesInstallationInformation: whether we give those who receive a
  #   consumer product what they need to install a modified version of its
  #   parts in it, as the GPL 3 asks; met by true, with no default.
  # - labelsModifiedAsOriginal: whether we name or label a modified version of
  #   a part, or what is derived from it, so that it is taken for the
  #   original, by the names its license reserves; met by false, with no
  #   default.
  # - sellsPartsAlone: whether we sell a part by itself, or license it for a
  #   fee of its own, which some licenses forbid; met by false, with no
  #   default.
  # Its licenseTerms says, by name, what a license licensure does not know
  # asks, as asks, a notice or nothing, with a reason, which also says that
  # license restricts nothing further.
  # A license that neither knows permits nothing, such as one nixpkgs calls
  # unfree, so a part under it is refused, and what is ours under it is
  # offered under no license.
  # A license with an exception that the exception's text is not about, such
  # as "MIT WITH GCC-exception-3.1", is one licensure does not know.
, policy ? { }
  # What licensure cannot know, or knows wrong, about each part, by its name.
  # Each key replaces what licensure knows of that, and leaves the rest.
  # Every declaration but a notice says why in its reason, for whoever reads
  # obligations.json.
  # - versions and onlyOutputs: the versions and outputs the entry is about,
  #   where not all; it applies only where no other output of the part is in
  #   the runtime closure.
  # - licenses: the licenses it is used under, where nixpkgs is wrong, as
  #   are.
  # - choice: which choice its licenses leave it is used under, where
  #   licensure would take another, as are.
  # - notice: which license files at the root of its source make its notice,
  #   as files, where there is a choice, and which are about nothing
  #   distributed, as excludedFiles; a file below the root counts only where
  #   files names it; or its notice outright, as text, where its source holds
  #   none; or, where its source holds none though it says it is under MIT,
  #   BSD-2-Clause, BSD-3-Clause or 0BSD, whose texts begin with a copyright
  #   to fill in and hold nothing else of any one licensor, that text as SPDX
  #   lists it with its copyright, as license, by its SPDX identifier, and
  #   copyright, the lines its notice begins with, such as
  #   "Copyright (c) 2025 Jane Doe".
  #   [check:ref NoticeLicenses]
  #   Any other license is refused, as its SPDX text would misattribute the
  #   part: that of ISC names ISC as its licensor, that of the LGPL 2.0 keeps
  #   the copyright of the license document itself, that of PostgreSQL keeps
  #   the copyright of the University of California beside the part's, and
  #   that of NCSA leaves the name of its licensor to fill in.
  # - sources: its source as paths, where that is not what nixpkgs builds it
  #   from, which is needed where its build edits its source in a way no diff
  #   can show, such as a binary file, and for an extra part whose source is
  #   owed; and where each of its sources can be fetched from, as origins, by
  #   the name a licenses page gives it, for each that licensure knows of no
  #   place to fetch from, such as a file of our own or a tarball a derivation
  #   made, which it refuses until it is given.
  #   A licenses page points at where each source can be fetched, which
  #   licensure knows by the URLs and hash of a derivation that fetches it, or
  #   its repository and revision, with the directory of what it fetches that
  #   the source is, where it is one, or by the revision of nixpkgs and the
  #   path in it of a file of nixpkgs.
  #   Where fetchurl ran more on what it fetched than fetchpatch's normalising
  #   of a patch, such as fetchpatch's reversing it, the page gives that
  #   script as postFetch too, as what is fetched is the source only once the
  #   script has run.
  #   An origin is one of fetched = { urls; hash; subpath; }, where any of
  #   the URLs will do, git = { repository; revision; hash; subpath; }, or
  #   nixpkgs = { revision; path; }, where hash is in SRI form, such as
  #   sha256-..., and it and subpath, the directory of what is fetched that
  #   is the source, may be left out.
  #   pkgs.licensure.lib.originOfFlakeInput says it of a flake input, or a
  #   directory of one, as nix/lib.nix documents.
  # - vendored: what code of other projects it holds, as code, and how that
  #   was found; each code says where its notice is, as noticeFiles,
  #   licenseFiles, spdxTexts, texts or inPartLicenseFiles, and may give its
  #   files, by path, so that it counts as modified only where they were
  #   changed rather than wherever the part was.
  # - cSources: whose each foreign file is that a Haskell package or a crate
  #   compiles or includes, by path: own, vendored, with the keys of the code
  #   of vendored, or unused; licensure finds those files from the cabal file
  #   of the directory a Haskell package's build builds, and takes these to be
  #   all it compiles where that holds none it can parse.
  # - obligations: that a notice, source or networkSource it is taken to owe
  #   is not owed, as false; networkSource says those an act runs it for never
  #   interact with it over a network, though its licenses must still permit
  #   running it.
  # - use: how it is used, as is, where the walk and the dynamic loader cannot
  #   tell: static, dynamic, shipped or none.
  #   none is refused for a part whose outputs are in the runtime closure, as
  #   a copy of it is handed on or run all the same.
  #   A crate that only build scripts depend on and whose source holds
  #   foreign files needs one, because only the build script knows whether it
  #   compiles them in.
  # - form: in which form it is in what is distributed, as is, where what its
  #   outputs hold does not tell: source, object or both.
  # - opaque: how the dependencies it vendors where no walk can see are
  #   accounted for, such as those of a Rust package that does not vendor its
  #   crates in a directory.
  # - isCompiledByGplCompatibleSoftware and offersChangesUnderPartLicenses:
  #   what the policy settings of those names say, of this part alone, as
  #   policy documents them, which counts over what the policy says.
  # A path inside a source may be neither absolute nor go up with .., and
  # among the files of vendored code or of cSources, one ending in a slash
  # covers everything under it.
, parts ? { }
  # Parts no walk finds, such as a web asset fetched with fetchurl, by name,
  # each with its version, licenses and use, and its form, obligations,
  # notice, sources, isCompiledByGplCompatibleSoftware and
  # offersChangesUnderPartLicenses as parts takes them, because no entry in
  # parts or in an act may say anything of it.
  # licensure cannot see how one compiled in or loaded was built, so where its
  # licenses ask what compiled it, its entry is to say.
  # It takes one to be unmodified, as the assumptions above say, so it asks
  # nothing of the changes made to it.
  # Every act holds every extra part, used as its use says: static, dynamic,
  # shipped, embedded, for what is compiled in, or served, for what is
  # compiled in and sent to those an act runs it for, such as a web asset
  # their browsers run.
  # One that is shipped, embedded or served is taken to be in both forms.
  # An act that runs a service gives those it is for copies of what it serves
  # them, but not of what is embedded.
  # A store path named for one, by its name and version, is taken to be it.
  # licenses.json lists each as of the kind other, because nothing says which
  # ecosystem it is from, while it tells Haskell packages and Rust crates
  # apart from the rest, so that parts of one name from different ecosystems
  # are not mistaken for each other.
  # pkgs.licensure.lib.npmPart writes the entry of one that is a package of
  # npm, as nix/lib.nix documents.
, extraParts ? { }
  # Libraries that are needed from outside the search path of the dynamic
  # loader, because the system provides them, by soname, each with why.
, systemLibraries ? { }
  # What licensure knows about parts many users distribute, in the form of
  # the two stages, which only a check of licensure itself replaces.
  # [ref:Known]
, known ? import ./known.nix
  # The date by which every change made to a part before it was built was
  # made, as YYYY-MM-DD or as a flake's lastModifiedDate, where some of their
  # licenses ask for it; by default that of the revision of nixpkgs, where its
  # flake records it.
  # Give it where nixpkgs is imported some other way, or where we change
  # parts ourselves.
  # It is never the time of the build, which would make it irreproducible.
, modificationDate ? null
  # The revision of nixpkgs, as a flake's rev, by which a licenses page points
  # at the files of nixpkgs a part is built with, such as the patches nixpkgs
  # keeps beside its expressions; by default that of nixpkgs, where its flake
  # records it.
  # Give it where nixpkgs is imported some other way, or a part whose source
  # is owed and is built with such a file is refused, as no licenses page
  # could say where that file can be fetched.
  # It must be a revision of nixpkgs as published, whose files are those the
  # parts are built with: licensure takes every file under the root of the
  # nixpkgs that builds them to be that revision's, so where that nixpkgs is
  # patched, or is a fork that does not publish the revision, a licenses page
  # would point at files other than those the parts were built with.
  # So give no revision of the nixpkgs a patched one is made of, and say
  # where each such file a part owes can be fetched from in its entry's
  # sources.origins instead.
, nixpkgsRevision ? null
}:
let
  # Each stage finds the revision of nixpkgs itself where it is not given.
  revision = if nixpkgsRevision == null then { } else { inherit nixpkgsRevision; };
  split = entries {
    inherit ours parts extraParts;
    actParts = builtins.mapAttrs (_: act: act.parts or { }) acts;
  };
  firstStage = obligations ({
    acts = builtins.mapAttrs (name: act: act // { parts = split.actParts.${name}; }) acts;
    inherit audiences policy systemLibraries;
    inherit (split) isOurs ourPackageNames ourDerivations copyrightHeld ourPaths extraParts parts;
    knownParts = known.parts;
    knownLicenseTerms = known.licenseTerms or { };
    knownNixos = known.nixos or [ ];
    knownSplices = known.splices or (_: { });
  } // revision);
in
fulfil
  ({
    obligations = firstStage;
    inherit (split) fulfilments actFulfilments;
    knownFulfilments = known.fulfilments;
  } // revision // (if modificationDate == null then { } else { inherit modificationDate; })) // {
  # What the builder returns keeps the first stage, for whoever reviews it.
  obligations = firstStage;
}
