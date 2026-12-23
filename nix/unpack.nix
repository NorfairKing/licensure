# What both stages read of a source, unpacked by a derivation of its own that
# depends on that source alone, so that every call over the source shares it
# and a change to anything else unpacks nothing again.
# [check:ref UnpackCommands]
{ lib
, runCommand
, zstd
, lzip
, unzip
, licensure-store
}:
let
  # The name of a source without the hash of its store path, which a source
  # inside a directory of the store has none of.
  nameOf = src:
    let
      base = baseNameOf (builtins.unsafeDiscardStringContext src);
      withoutHash = builtins.match "[0-9a-z]{32}-(.*)" base;
    in
    if withoutHash == null then base else builtins.head withoutHash;
  tools = [ licensure-store zstd lzip unzip ];
in
{
  # All of a source, or the files at its top alone.
  unpackedOf = { src, whole }:
    runCommand "${nameOf src}-${if whole then "whole" else "top"}" { nativeBuildInputs = tools; } ''
      licensure-store unpack \
        --src ${lib.escapeShellArg src} \
        ${lib.optionalString whole "--whole"} \
        --out-dir "$out"
    '';

  # The files of a source that fulfilments name, beside links to what was
  # unpacked of it, if anything was.
  # The files are sorted, so that calls naming the same ones share this.
  extractedOf = { src, files, unpacked }:
    runCommand "${nameOf src}-named-files" { nativeBuildInputs = tools; } ''
      licensure-store extract \
        --src ${lib.escapeShellArg src} \
        ${lib.optionalString (unpacked != null) "--unpacked-dir ${unpacked}"} \
        ${lib.concatMapStringsSep " " (file: "--file ${lib.escapeShellArg file}") (lib.sort lib.lessThan (lib.unique files))} \
        --out-dir "$out"
    '';
}
