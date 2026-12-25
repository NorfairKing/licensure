# What cargo metadata says of the crates of a Rust package, asked in the
# environment its own build sets up, so with the crates it vendors, for the
# platform it is built for and with the features it is built with, and with
# the store path of each vendored crate's source, in metadata.json, and, in
# crates, the record of how its build changed each copy of a crate that it
# compiles, by the time it builds, where that copy differs from its source.
# [ref:CargoMetadata]
{ lib, licensure-records }:
let
  inherit (import ./derivations.nix) nameOf isSet fetchedDepsOf;

  # How a Rust package's build builds its crates, and where it keeps those it
  # vendors, by what its derivation says, as nixpkgs' buildRustPackage and
  # crane set it.
  # The package is one that mkDerivation builds, which keeps its stdenv,
  # because only such a package can be overridden to ask cargo in its own
  # environment.
  cargoMetadataArgs = pkg: attrs:
    let
      setTo = value: if isSet value then toString value else null;
      # licensure-records takes each option and its value as separate
      # arguments, as toCommandLineShellGNU, which joins them with =, would not.
      optionThenValue = optionName: {
        option = "--${optionName}";
        sep = null;
        explicitBool = false;
      };
    in
    lib.cli.toCommandLineShell optionThenValue {
      target = pkg.stdenv.hostPlatform.rust.rustcTarget;
      subdir = setTo (attrs.buildAndTestSubdir or null);
      cargo-build-features = setTo (attrs.cargoBuildFeatures or null);
      cargo-build-no-default-features = setTo (attrs.cargoBuildNoDefaultFeatures or null);
      cargo-extra-args = setTo (attrs.cargoExtraArgs or null);
      cargo-build-flags = setTo (attrs.cargoBuildFlags or null);
      cargo-deps = if attrs ? cargoDeps && attrs.cargoDeps != null then "${attrs.cargoDeps}" else null;
    };

  # [tag:OverrideOut] Overriding a package given by one of its outputs, such
  # as its bin, gives that output of the result, which an override that keeps
  # only out lacks, so override its out output instead.
  cargoMetadataOf = pkg:
    pkg.out.overrideAttrs (finalAttrs: old: {
      name = "${nameOf pkg}-cargo-metadata";
      outputs = [ "out" ];
      separateDebugInfo = false;
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ licensure-records ];
      buildPhase = ''
        licensure-records cargo-metadata ${cargoMetadataArgs pkg finalAttrs} --build-top "$NIX_BUILD_TOP" --out-dir "$out"
      '';
      doCheck = false;
      doInstallCheck = false;
      dontInstall = true;
      dontFixup = true;
      # crane would otherwise install its cargo artifacts into the output,
      # which holds only the metadata.
      doInstallCargoArtifacts = false;
    } // fetchedDepsOf pkg);
in
cargoMetadataOf
