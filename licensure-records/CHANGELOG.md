# Changelog

## [Unreleased]

### Added

* The `licensure-records` executable, which writes records of how nixpkgs changes what it builds.
* A record's changes.json says of each file whether its diff shows how its contents changed, and how its mode changed.
* The diff of a file the build creates or removes says its mode, as git writes it.
