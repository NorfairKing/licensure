# Helpers that write entries of the builder, as pkgs.licensure.lib, for what
# many users have to say alike.
{ lib
, fetchurl
, runCommand
, zstd
, lzip
, unzip
, licensure-store
}:
let
  unpack = import ./unpack.nix { inherit lib runCommand zstd lzip unzip licensure-store; };
in
{
  # Where the source of a part can be fetched from, as an entry's
  # sources.origins says it, where it is a flake input, or a directory of one,
  # such as a Haskell package that an overlay builds from a tarball made of
  # the input, which no derivation fetches.
  # An input knows its revision and hash, but not its repository, so give
  # either locked, the locked attribute of its node in the lock file of the
  # flake that has it as an input, or the result of builtins.parseFlakeRef of
  # a locked reference, of which licensure knows the repositories of github,
  # gitlab and sourcehut, on any host, and git, but for a repository on this
  # machine alone; or the repository outright.
  # subpath is the directory of the input that is the source, if not all of
  # it.
  originOfFlakeInput = { input, locked ? null, repository ? null, subpath ? null }:
    let
      fail = message: throw "licensure.lib.originOfFlakeInput: ${message}";
      repositories = {
        github = "https://${locked.host or "github.com"}/${locked.owner}/${locked.repo}";
        gitlab = "https://${locked.host or "gitlab.com"}/${locked.owner}/${locked.repo}";
        sourcehut = "https://${locked.host or "git.sr.ht"}/${locked.owner}/${locked.repo}";
        # A repository on this machine alone, by a file URL or a path, is
        # none a licenses page could point at.
        git =
          if builtins.match "[a-z][a-z0-9+.-]*://.*" locked.url == null || lib.hasPrefix "file://" locked.url
          then fail "the input is locked as the git repository ${locked.url}, which only this machine has; give the repository it can be fetched from"
          else locked.url;
      };
      found =
        if (locked == null) == (repository == null)
        then fail "give either the input's locked, from its node in the lock file, or its repository"
        else if repository != null
        then repository
        else if (locked.rev or null) != input.rev
        then fail "the input is at revision ${input.rev}, but its locked is at ${locked.rev or "none"}, so it is not that input's"
        else repositories.${locked.type} or (fail "licensure knows no repository of an input locked as ${locked.type}; give its repository");
    in
    if !(input ? rev)
    then fail "the input has no revision, as one whose tree is dirty has none, so no licenses page could point at it"
    else {
      git = {
        repository = found;
        revision = input.rev;
        hash = input.narHash;
      } // lib.optionalAttrs (subpath != null) { inherit subpath; };
    };

  # The entry of an extra part that is a package of the npm registry, such as
  # a web asset fetched from a CDN that serves npm packages, given its name
  # there, its version, the hash of its tarball, its licenses and its use, as
  # extraParts takes them.
  # Its notice is the license file of the tarball, named by licenseFile, and,
  # where withSource is true, as for one whose licenses ask for its source,
  # its source is the tarball, which a licenses page points at in the
  # registry; licensure refuses sources a part does not owe.
  # Where the tarball holds no such license file, making its notice fails,
  # listing what it holds.
  # Where licenseFile is null, as for one whose licenses ask for no notice,
  # it has none; licensure refuses a notice a part does not owe.
  npmPart = { name, version, hash, licenses, use, licenseFile ? "LICENSE", withSource ? false }:
    let
      tarball = fetchurl {
        url = "https://registry.npmjs.org/${name}/-/${baseNameOf name}-${version}.tgz";
        inherit hash;
      };
      # npm puts every file of a package in the directory package of its
      # tarball.
      file = "package/${licenseFile}";
      extracted = unpack.extractedOf { src = tarball; files = [ file ]; unpacked = null; };
      # The files at the top of the tarball, to choose the license file of
      # where it is not where licenseFile says.
      top = unpack.unpackedOf { src = tarball; whole = false; };
      notice = runCommand "${lib.strings.sanitizeDerivationName "${name}-${version}"}-notice" { } ''
        if [ -f ${lib.escapeShellArg "${extracted}/${file}"} ]; then
          cp ${lib.escapeShellArg "${extracted}/${file}"} "$out"
        else
          echo ${lib.escapeShellArg "licensure.lib.npmPart: ${name} ${version}: its tarball holds no ${file}, so give the name of its license file as licenseFile; what its directory package holds is:"} >&2
          ls -A ${top}/package >&2
          exit 1
        fi
      '';
    in
    {
      inherit version licenses use;
    } // lib.optionalAttrs (licenseFile != null) {
      notice.text = notice;
    } // lib.optionalAttrs withSource {
      sources = {
        paths = [ tarball ];
        reason = "It is the package as npm publishes it, which holds what is distributed of it.";
      };
    };
}
