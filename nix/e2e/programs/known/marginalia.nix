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
in
{
  parts = {
    inherit (shared.parts) gcc glibc openssl rustc xgcc;
    # It has the C library alone.
    zlib = builtins.removeAttrs shared.parts.zlib [ "cSources" ] // { versions = [ "1.3.2" ]; };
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
        ];
        unused = [ "libgit2/deps/ntlmclient/" "libgit2/deps/winhttp/" "libgit2/deps/zlib/" "libgit2/src/cli/" "libgit2/script/" ];
      };
      reason = "Its build script compiles libgit2's src/libgit2 and src/util, with its bundled llhttp, xdiff and PCRE, and takes zlib from libz-sys; NTLM, winhttp and the command line program are never compiled. libgit2's own files hold the basename of Android, under BSD-2-Clause, and xoroshiro256**, dedicated to the public domain.";
    };
    libssh2-sys = {
      versions = [ "0.3.1" ];
      cSources.vendored = [{ name = "libssh2"; licenses = [ "BSD-3-Clause" ]; files = [ "libssh2/" ]; }];
      reason = "Everything foreign under it is libssh2's.";
    };
    libz-sys = {
      versions = [ "1.1.29" ];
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
      versions = [ "0.9.116" ];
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
      versions = [ "0.1.7" ];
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
  fulfilments = { inherit (shared.fulfilments) glibc rustc; };
}
