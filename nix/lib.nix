# Helpers that write entries of the builder, as pkgs.licensure.lib, for what
# many users have to say alike.
{ lib }:
{
  # Where the source of a part can be fetched from, as an entry's
  # sources.origins says it, where it is a flake input, or a directory of one,
  # such as a Haskell package that an overlay builds from a tarball made of
  # the input, which no derivation fetches.
  # An input knows its revision and hash, but not its repository, so give
  # either locked, the locked attribute of its node in the lock file of the
  # flake that has it as an input, or the result of builtins.parseFlakeRef of
  # a locked reference, of which licensure knows the repositories of github,
  # gitlab, sourcehut and git; or the repository outright.
  # subpath is the directory of the input that is the source, if not all of
  # it.
  originOfFlakeInput = { input, locked ? null, repository ? null, subpath ? null }:
    let
      fail = message: throw "licensure.lib.originOfFlakeInput: ${message}";
      repositories = {
        github = "https://github.com/${locked.owner}/${locked.repo}";
        gitlab = "https://${locked.host or "gitlab.com"}/${locked.owner}/${locked.repo}";
        sourcehut = "https://${locked.host or "git.sr.ht"}/${locked.owner}/${locked.repo}";
        git = locked.url;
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
}
