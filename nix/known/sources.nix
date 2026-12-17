{
  acl.sources.reason = "nixpkgs builds it from its src and patches alone; its only postPatch runs patchShebangs.";
  attr.sources.reason = "nixpkgs builds it from its src and patches alone; its only postPatch runs patchShebangs on install scripts.";
  audit.sources.reason = "nixpkgs builds it from its src alone (it has no patches); its postPatch only points a swig interface file at the Linux headers path.";
  coreutils.sources.reason = "nixpkgs builds it from its src and its one patch alone; its postPatch only edits or stubs out test scripts and gnulib test programs, which are not part of the installed program.";
  db.sources.reason = "nixpkgs builds it from its src and its four patches alone (the gcc15 patch is fetched by fetchpatch and is among the sources); the build only regenerates the configure script from files in the tarball.";
  libcap-ng.sources.reason = "nixpkgs builds it from its src and its two fetched patches alone; its postPatch only creates an empty NEWS file and rewrites an install path in utils/captest.c.";
  libxcrypt.sources.reason = "nixpkgs builds it from its src and its one patch alone; its postPatch only edits a path in build-aux/m4-autogen/config.guess.";
  lz4.sources.reason = "nixpkgs builds it from its src and its one fetched patch (CVE-2025-62813) alone.";
  perl.sources.reason = "nixpkgs builds it from its src and its three patches alone on a native build (the perl-cross sources are only added when cross compiling, and the list of injected CPAN distributions is empty); its preConfigure only writes build configuration files.";
  postgresql.sources.reason = "nixpkgs builds postgresql and libpq from the same src and patches alone (libpq uses a subset of the patches); their postPatch steps only edit and append to makefiles and a test schedule.";
  systemd-minimal-libs.sources.reason = "nixpkgs builds it, a library-only variant of systemd, from the systemd src and its five patches alone; its postPatch and preConfigure only substitute paths and patch shebangs.";
  util-linux.sources.reason = "nixpkgs builds util-linux and its minimal variant from its src and its one patch alone; its postPatch only patches shebangs and edits paths.";
  Clone.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  DateTime.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  DBD-Pg.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  DBI.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  libintl-perl.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  List-MoreUtils-XS.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  Params-Util.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  PerlIO-utf8_strict.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  Sub-Identify.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
  TermReadKey.sources.reason = "buildPerlPackage builds it from its CPAN distribution, with the patches nixpkgs applies, alone.";
}
