# What licensure needs to know about the parts of marginalia beyond
# nix/known.nix, as its own flake's check would.
let
  shared = import ./shared.nix;

  # A tree-sitter grammar, whose foreign files are its parser and scanner and
  # the headers the tree-sitter CLI generates with them.
  grammar = versions: own: {
    inherit versions;
    cSources.own = own;
    reason = "Its parser, and the headers beside it, are what the tree-sitter CLI generated from its grammar, and its scanner is its own.";
  };

  # The notice of a crate of tree-sitter, which holds no license file, but
  # whose repository does.
  grammarNotice = name: commit: {
    text = ./notices/${name}.txt;
    reason = "Its crate holds no license file, and its Cargo.toml says it is under MIT; this is the LICENSE of its repository at ${commit}, which it was published from.";
  };
in
{
  parts = {
    inherit (shared.parts) gcc glibc openssl xgcc;
    # It has the C library alone.
    zlib = builtins.removeAttrs shared.parts.zlib [ "cSources" ] // { versions = [ "1.4" ]; };
    libgit2-sys = {
      versions = [ "0.17.0+1.8.1" ];
      cSources = {
        vendored = [
          {
            name = "libgit2";
            licenses = [ "GPL-2.0-only WITH GCC-exception-2.0" "BSD-2-Clause" "CC0-1.0" ];
            files = [ "libgit2/include/" "libgit2/src/libgit2/" "libgit2/src/util/" ];
          }
          { name = "LibXDiff"; licenses = [ "LGPL-2.1-or-later" ]; files = [ "libgit2/deps/xdiff/" ]; }
          { name = "llhttp"; licenses = [ "MIT" ]; files = [ "libgit2/deps/llhttp/" ]; }
          { name = "PCRE"; licenses = [ "BSD-3-Clause" ]; files = [ "libgit2/deps/pcre/" ]; }
          { name = "SHA-1 collision detection"; licenses = [ "MIT" ]; files = [ "libgit2/src/util/hash/sha1dc/" ]; }
          { name = "The SHA-256 of RFC 6234"; licenses = [ "BSD-3-Clause" ]; files = [ "libgit2/src/util/hash/rfc6234/" ]; }
          { name = "Portions of the headers of OpenSSL"; licenses = [ "OpenSSL" ]; files = [ "libgit2/src/libgit2/streams/openssl_dynamic.h" ]; }
          { name = "khash by Attractive Chaos"; licenses = [ "MIT" ]; files = [ "libgit2/src/util/khash.h" ]; }
          { name = "Timsort by Christopher Swenson"; licenses = [ "MIT" ]; files = [ "libgit2/src/util/tsort.c" ]; }
          { name = "The UTF-8 decoder of the Public Software Group"; licenses = [ "MIT" ]; files = [ "libgit2/src/util/utf8.c" ]; }
          { name = "MurmurHash3 by Austin Appleby, and bsearch of BSD"; licenses = [ "publicDomain" "BSD-3-Clause" ]; files = [ "libgit2/src/util/util.c" ]; }
          { name = "wildmatch by Rich Salz"; licenses = [ "LicenseRef-Rich-Salz" ]; files = [ "libgit2/src/util/wildmatch.c" ]; }
        ];
        unused = [ "libgit2/deps/ntlmclient/" "libgit2/deps/winhttp/" "libgit2/deps/zlib/" "libgit2/src/cli/" "libgit2/script/" ];
      };
      reason = "Its build script compiles libgit2's src/libgit2 and src/util, with its bundled llhttp, xdiff and PCRE, and takes zlib from libz-sys; NTLM, winhttp and the command line program are never compiled. libgit2's own files hold the basename of Android, under BSD-2-Clause, and xoroshiro256**, dedicated to the public domain; src/util holds khash, Swenson's Timsort, the UTF-8 decoder of the Public Software Group, and in util.c MurmurHash3 and the bsearch of BSD, and the wildmatch of Rich Salz, under the terms its COPYING gives.";
    };
    libssh2-sys = {
      versions = [ "0.3.4" ];
      cSources.vendored = [
        { name = "libssh2"; licenses = [ "BSD-3-Clause" ]; files = [ "libssh2/" ]; }
        { name = "bcrypt_pbkdf by Ted Unangst"; licenses = [ "ISC" ]; files = [ "libssh2/src/bcrypt_pbkdf.c" ]; }
        { name = "Blowfish by Niels Provos"; licenses = [ "BSD-3-Clause" ]; files = [ "libssh2/src/blowfish.c" ]; }
        { name = "chacha20-poly1305 by Damien Miller"; licenses = [ "ISC" ]; files = [ "libssh2/src/cipher-chachapoly.c" "libssh2/src/cipher-chachapoly.h" ]; }
        { name = "ChaCha by D. J. Bernstein"; licenses = [ "publicDomain" ]; files = [ "libssh2/src/chacha.c" "libssh2/src/chacha.h" ]; }
        { name = "Poly1305 by Andrew Moon"; licenses = [ "publicDomain" ]; files = [ "libssh2/src/poly1305.c" "libssh2/src/poly1305.h" ]; }
      ];
      reason = "Everything foreign under it is libssh2's, which holds the code of others that libssh2 of nixpkgs compiles in, as nix/known.nix says; the code its agent.c takes from the Windows port of OpenSSH is only compiled for Windows.";
    };
    libz-sys = {
      versions = [ "1.1.33" ];
      cSources = {
        own = [ "src/smoke.c" ];
        vendored = [
          { name = "zlib"; licenses = [ "Zlib" ]; files = [ "src/zlib/" ]; }
          { name = "zlib-ng"; licenses = [ "Zlib" ]; files = [ "src/zlib-ng/" ]; }
        ];
      };
      reason = "Its build script compiles its copy of zlib, or of zlib-ng, only where no zlib of the system is found.";
    };
    openssl-sys = {
      versions = [ "0.9.118" ];
      cSources.own = [ "build/expando.c" ];
      reason = "Its build script only preprocesses build/expando.c, to read which version of OpenSSL it builds against.";
    };
    tree-sitter = {
      versions = [ "0.24.7" ];
      cSources = {
        own = [ "include/" "src/" ];
        vendored = [{ name = "ICU"; licenses = [ "Unicode-DFS-2016" ]; files = [ "src/unicode/" ]; }];
        unused = [ "src/wasm/" ];
      };
      reason = "src/unicode holds headers of ICU, under its license since ICU 58; src/wasm is only compiled with its wasm feature.";
    };
    tree-sitter-language = {
      versions = [ "0.1.9" ];
      cSources.unused = [ "wasm/" ];
      reason = "Its wasm directory is the C library it builds grammars with for WebAssembly, which nothing builds for this platform.";
    };
    tree-sitter-c = grammar [ "0.23.4" ] [ "src/" ];
    tree-sitter-go = grammar [ "0.23.4" ] [ "src/" ];
    tree-sitter-haskell = grammar [ "0.23.1" ] [ "src/" ];
    tree-sitter-javascript = grammar [ "0.23.1" ] [ "src/" ];
    tree-sitter-nix = grammar [ "0.0.2" ] [ "src/" ];
    tree-sitter-python = grammar [ "0.23.6" ] [ "src/" ];
    tree-sitter-rust = grammar [ "0.23.3" ] [ "src/" ];
    tree-sitter-typescript = grammar [ "0.23.2" ] [ "common/" "tsx/src/" "typescript/src/" ];
  };
  fulfilments = {
    inherit (shared.fulfilments) glibc;
    libgit2-sys = {
      sources.reason = "crane builds marginalia with its crate as crates.io publishes it, which the Cargo.lock of marginalia pins by its checksum.";
      vendored = {
        libgit2.licenseFiles = [ "libgit2/COPYING" ];
        LibXDiff = {
          noticeFiles = [ "libgit2/deps/xdiff/xdiffi.c" ];
          spdxTexts = [ "LGPL-2.1-or-later" ];
        };
        llhttp.licenseFiles = [ "libgit2/deps/llhttp/LICENSE-MIT" ];
        PCRE.licenseFiles = [ "libgit2/deps/pcre/LICENCE" ];
        "SHA-1 collision detection" = {
          noticeFiles = [ "libgit2/src/util/hash/sha1dc/sha1.c" ];
          spdxTexts = [ "MIT" ];
        };
        "The SHA-256 of RFC 6234".noticeFiles = [ "libgit2/src/util/hash/rfc6234/sha.h" ];
        "Portions of the headers of OpenSSL".noticeFiles = [ "libgit2/src/libgit2/streams/openssl_dynamic.h" ];
        "khash by Attractive Chaos".noticeFiles = [ "libgit2/src/util/khash.h" ];
        "Timsort by Christopher Swenson" = {
          noticeFiles = [ "libgit2/src/util/tsort.c" ];
          spdxTexts = [ "MIT" ];
        };
        "The UTF-8 decoder of the Public Software Group".noticeFiles = [ "libgit2/src/util/utf8.c" ];
        "MurmurHash3 by Austin Appleby, and bsearch of BSD".noticeFiles = [ "libgit2/src/util/util.c" ];
        "wildmatch by Rich Salz" = {
          noticeFiles = [ "libgit2/src/util/wildmatch.c" ];
          # Its terms are a section of the COPYING of libgit2, copied verbatim.
          texts = [ ./notices/libgit2-wildmatch.txt ];
        };
      };
    };
    libssh2-sys.vendored = {
      libssh2.licenseFiles = [ "libssh2/COPYING" ];
      "bcrypt_pbkdf by Ted Unangst".noticeFiles = [ "libssh2/src/bcrypt_pbkdf.c" ];
      "Blowfish by Niels Provos".noticeFiles = [ "libssh2/src/blowfish.c" ];
      "chacha20-poly1305 by Damien Miller".noticeFiles = [ "libssh2/src/cipher-chachapoly.c" ];
    };
    tree-sitter = grammarNotice "tree-sitter" "5e8760bf462ce7b19b3d2396d5b7860f3906a297" // {
      vendored.ICU.licenseFiles = [ "src/unicode/LICENSE" ];
    };
    tree-sitter-c = grammarNotice "tree-sitter-c" "3efee11f784605d44623d7dadd6cd12a0f73ea92";
    tree-sitter-go = grammarNotice "tree-sitter-go" "3c3775faa968158a8b4ac190a7fda867fd5fb748";
    tree-sitter-haskell = grammarNotice "tree-sitter-haskell" "c30d812bc90827f1a54106a25bc9a6307f5cdcec";
    tree-sitter-javascript = grammarNotice "tree-sitter-javascript" "3a837b6f3658ca3618f2022f8707e29739c91364";
    tree-sitter-nix = grammarNotice "tree-sitter-nix" "0f561100bfe7a185ce191ac5fdc9fc9dacc3b69e";
    tree-sitter-python = grammarNotice "tree-sitter-python" "bffb65a8cfe4e46290331dfef0dbf0ef3679de11";
    tree-sitter-rust = grammarNotice "tree-sitter-rust" "3d087c3df25286140393ddecc339208fae107149";
    tree-sitter-typescript = grammarNotice "tree-sitter-typescript" "f975a621f4e7f532fe322e13c4f79495e0a7b2e7";
    utf8_iter = {
      licenseFiles = [ "COPYRIGHT" "LICENSE-APACHE" ];
      reason = "It is taken under Apache-2.0, and COPYRIGHT names its holder, says it is under Apache-2.0 or MIT, at the recipient's choice, and carries the notice of the code of Rust it adapts.";
    };
    utf_types = {
      licenseFiles = [ "COPYRIGHT" "LICENSE-APACHE" ];
      reason = "It is taken under Apache-2.0, and COPYRIGHT names its holder and says it is under Apache-2.0 or MIT, at the recipient's choice.";
    };
  };
}
