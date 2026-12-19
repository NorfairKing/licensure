# What licensure needs to know about the parts of bevel beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;

  # A crate whose COPYRIGHT says which licenses it is under, at the
  # recipient's choice, taken here under MIT.
  copyrightAndMit = {
    licenseFiles = [ "COPYRIGHT" "LICENSE-MIT" ];
    reason = "It is taken under MIT, and COPYRIGHT says it is under Apache-2.0 or MIT, at the recipient's choice.";
  };

  # A crate of the Bytecode Alliance whose COPYRIGHT says it is under Apache-2.0
  # with LLVM's exception, Apache-2.0 or MIT, at the recipient's choice, taken
  # under Apache-2.0 with LLVM's exception, which licensure picks because, of
  # choices that ask as much, it takes the one listed first.
  copyrightAndLlvm = {
    licenseFiles = [ "COPYRIGHT" "LICENSE-Apache-2.0_WITH_LLVM-exception" ];
    reason = "It is taken under Apache-2.0 with LLVM's exception, whose text LICENSE-Apache-2.0_WITH_LLVM-exception is, and COPYRIGHT says it is under that, Apache-2.0 or MIT, at the recipient's choice.";
  };

  # The MIT license of wezterm's repository, which its crates of their own do
  # not hold.
  wezterm = commit: {
    text = ./notices/wezterm.txt;
    reason = "Its crate holds no license file, and its Cargo.toml says it is under MIT; this is the MIT license at the top of LICENSE.md in wezterm's repository at ${commit}, which it was published from; the rest of that file is about fonts of wezterm, which it does not hold.";
  };
in
{
  parts = {
    inherit (shared.parts) brotli curl elfutils gcc glibc json-c krb5 libffi libpsl musl nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list rustc sqlite time-hourglass xgcc xz zlib zstd;
    nix = {
      versions = [ "0.29.0" "0.32.0" ];
      cSources.unused = [ "test/" ];
      reason = "Its only foreign file is a kernel module its tests load.";
    };
    psm = {
      versions = [ "0.1.32" ];
      cSources.own = [ "src/arch/" ];
      reason = "Its foreign files are its own assembly for each platform, of which its build script assembles only that of the target.";
    };
    stacker = {
      versions = [ "0.1.25" ];
      cSources.own = [ "src/arch/" ];
      reason = "Its foreign files are its own, and its build script compiles them only for Windows.";
    };
    signal-hook = {
      versions = [ "0.3.18" ];
      cSources.own = [ "src/low_level/extract.c" ];
      reason = "Its only foreign file is its own.";
    };
    sqlite3-src = {
      versions = [ "0.7.2" ];
      cSources.vendored = [{ name = "SQLite"; licenses = [ "publicDomain" ]; files = [ "source/" ]; }];
      reason = "Its source directory is the amalgamation of SQLite and its shell.";
    };
  };
  fulfilments = {
    inherit (shared.fulfilments) glibc musl ngtcp2 rustc;
    euclid = copyrightAndMit;
    linux-raw-sys = copyrightAndLlvm;
    mac_address = {
      licenseFiles = [ "LICENSE-MIT" ];
      excludedLicenseFiles = [ "LICENSE-APACHE2.0" ];
      reason = "It is under MIT or Apache-2.0, at the recipient's choice, and taken under MIT.";
    };
    minimal-lexical = {
      licenseFiles = [ "LICENSE.md" "LICENSE-MIT" ];
      reason = "It is taken under MIT, and LICENSE.md says it is under Apache-2.0 or MIT, and carries the notice of the code of Go its compact feature compiles in.";
    };
    nucleo-matcher.sources.reason = "rustPlatform builds bevel-select with its crate as crates.io publishes it, which the Cargo.lock of bevel-select pins by its checksum.";
    rand_core = copyrightAndMit;
    rustix = copyrightAndLlvm;
    ratatui-termina = {
      text = ./notices/ratatui.txt;
      reason = "Its crate holds no license file, and its Cargo.toml says it is under MIT; this is the LICENSE of ratatui's repository at e665c36cb14752a61cd777fbd06dbef8474f2add, which it was published from.";
    };
    siphasher = {
      licenseFiles = [ "COPYING" "LICENSE-MIT" ];
      reason = "It is taken under MIT, and COPYING names its holders and says it is under Apache-2.0 or MIT, at the recipient's choice.";
    };
    typenum = {
      licenseFiles = [ "LICENSE" "LICENSE-MIT" ];
      reason = "It is taken under MIT, and LICENSE says it is under MIT or Apache-2.0, at the recipient's choice.";
    };
    unicode-segmentation = copyrightAndMit;
    unicode-truncate = copyrightAndMit;
    unicode-width = copyrightAndMit;
    vtparse = wezterm "edeae72b5fc55c7fa4aa1d08bbefd08c5493f757";
    wezterm-bidi = {
      licenseFiles = [ "LICENSE.md" ];
      reason = "LICENSE.md holds both its MIT license and the license of the Unicode data it is derived from.";
    };
    wezterm-input-types = wezterm "d5ca5509b95edc31291ba29bd1fcbf3f0b12c92d";
  };
}
