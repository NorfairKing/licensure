# The helpers of pkgs.licensure.lib that write entries, checked as they
# evaluate: each case, what it is given, and what it must give.
{ pkgs }:
let
  inherit (pkgs) lib;
  inherit (pkgs.licensure.lib) originOfFlakeInput npmPart;

  # Whether evaluating something fails, as a helper given what it cannot use
  # must.
  fails = value: !(builtins.tryEval (builtins.deepSeq value value)).success;

  # A flake input as a flake's outputs function receives it, of which only its
  # revision and hash matter here.
  input = {
    rev = "e34b14e9e01a16fcc62dadd754d6fb9cf4d85a34";
    narHash = "sha256-kvvHLDegVyD42b5Q66vVOoFvetXiO62HctXxtIPDvLA=";
  };
  # Its node in a lock file, as each kind of input locks.
  lockedAs = type: attrs: { inherit type; inherit (input) rev narHash; } // attrs;
  originAt = repository: {
    git = {
      inherit repository;
      revision = input.rev;
      hash = input.narHash;
    };
  };

  cases = {
    "an input of GitHub is of its repository there" =
      originOfFlakeInput { inherit input; locked = lockedAs "github" { owner = "NorfairKing"; repo = "opt-env-conf"; }; }
      == originAt "https://github.com/NorfairKing/opt-env-conf";
    "an input of a GitHub Enterprise is of its repository on that host" =
      originOfFlakeInput { inherit input; locked = lockedAs "github" { host = "github.example.org"; owner = "o"; repo = "r"; }; }
      == originAt "https://github.example.org/o/r";
    "an input of GitLab is of its repository there" =
      originOfFlakeInput { inherit input; locked = lockedAs "gitlab" { owner = "group"; repo = "project"; }; }
      == originAt "https://gitlab.com/group/project";
    "an input of a GitLab of its own is of its repository on that host" =
      originOfFlakeInput { inherit input; locked = lockedAs "gitlab" { host = "gitlab.example.org"; owner = "group"; repo = "project"; }; }
      == originAt "https://gitlab.example.org/group/project";
    "an input of sourcehut is of its repository there" =
      originOfFlakeInput { inherit input; locked = lockedAs "sourcehut" { owner = "~someone"; repo = "project"; }; }
      == originAt "https://git.sr.ht/~someone/project";
    "an input of git is of its repository" =
      originOfFlakeInput { inherit input; locked = lockedAs "git" { url = "https://example.org/project.git"; }; }
      == originAt "https://example.org/project.git";
    "a locked reference is of its repository" =
      originOfFlakeInput { inherit input; locked = builtins.parseFlakeRef "github:NorfairKing/opt-env-conf/${input.rev}"; }
      == originAt "https://github.com/NorfairKing/opt-env-conf";
    "an input is of the repository given" =
      originOfFlakeInput { inherit input; repository = "https://example.org/mirror.git"; }
      == originAt "https://example.org/mirror.git";
    "a directory of an input is that directory of its repository" =
      originOfFlakeInput { inherit input; locked = lockedAs "github" { owner = "NorfairKing"; repo = "opt-env-conf"; }; subpath = "opt-env-conf"; }
      == { git = (originAt "https://github.com/NorfairKing/opt-env-conf").git // { subpath = "opt-env-conf"; }; };
    "an input given neither its locked nor its repository fails" =
      fails (originOfFlakeInput { inherit input; });
    "an input given both its locked and its repository fails" =
      fails (originOfFlakeInput { inherit input; locked = lockedAs "github" { owner = "o"; repo = "r"; }; repository = "https://example.org/r.git"; });
    "an input given the locked of another revision fails" =
      fails (originOfFlakeInput { inherit input; locked = lockedAs "github" { owner = "o"; repo = "r"; rev = "0000000000000000000000000000000000000000"; }; });
    "an input of git in a local repository fails, as no one else can fetch from it" =
      fails (originOfFlakeInput { inherit input; locked = lockedAs "git" { url = "file:///home/someone/project"; }; })
      && fails (originOfFlakeInput { inherit input; locked = lockedAs "git" { url = "/home/someone/project"; }; });
    "an input locked as what has no repository fails" =
      fails (originOfFlakeInput { inherit input; locked = lockedAs "path" { path = "/somewhere"; }; });
    "an input without a revision fails" =
      fails (originOfFlakeInput { input = removeAttrs input [ "rev" ]; repository = "https://example.org/r.git"; });
    "a package of npm is fetched from its tarball in the registry" =
      (builtins.head (npmPart { name = "htmx.org"; version = "2.0.8"; hash = lib.fakeHash; licenses = [ "0BSD" ]; use = "served"; withSource = true; }).sources.paths).urls
      == [ "https://registry.npmjs.org/htmx.org/-/htmx.org-2.0.8.tgz" ];
    "a scoped package of npm is fetched from its tarball in the registry, named without its scope" =
      (builtins.head (npmPart { name = "@scope/pkg"; version = "1.0.0"; hash = lib.fakeHash; licenses = [ "MIT" ]; use = "served"; withSource = true; }).sources.paths).urls
      == [ "https://registry.npmjs.org/@scope/pkg/-/pkg-1.0.0.tgz" ];
    "a package of npm owes no source unless it says so" =
      !((npmPart { name = "htmx.org"; version = "2.0.8"; hash = lib.fakeHash; licenses = [ "0BSD" ]; use = "served"; }) ? sources);
    "a package of npm whose licenseFile is null has no notice, as for one whose license asks for none" =
      npmPart { name = "htmx.org"; version = "2.0.8"; hash = lib.fakeHash; licenses = [ "0BSD" ]; use = "served"; licenseFile = null; }
      == { version = "2.0.8"; licenses = [ "0BSD" ]; use = "served"; };
    "a package of npm is listed by its version, licenses and use" =
      removeAttrs (npmPart { name = "htmx.org"; version = "2.0.8"; hash = lib.fakeHash; licenses = [ "0BSD" ]; use = "served"; }) [ "notice" ]
      == { version = "2.0.8"; licenses = [ "0BSD" ]; use = "served"; };
  };
  failed = builtins.attrNames (lib.filterAttrs (_: passed: !passed) cases);
in
assert lib.assertMsg (failed == [ ]) "licensure's lib: these cases failed: ${lib.concatStringsSep "; " failed}";
pkgs.runCommand "e2e-lib" { } "touch $out"
