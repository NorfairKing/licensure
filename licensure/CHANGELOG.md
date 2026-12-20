# Changelog

## [Unreleased]

### Added

* `Licensure`: the licenses a licenses page lists, and reading them.
* The `licensure` executable, which checks the licenses of what a set of Nix packages distributes.

### Fixed

* A binary file that a build edits without a patch and whose mode it changes too no longer counts as shown by its record of changes: whether a diff shows how a file changed is now read from what the record says of the file, rather than from how its diff starts.
