# What licensure's own release, and checks.known, accept.
{
  # Built from this repository and its author's own libraries, so what they
  # are built with is licensure's release to account for.
  isOurs = name: builtins.elem name [ "licensure" "licensure-known-check" "licensure-known-rust" "licensure-known-tools" "opt-env-conf" ];
  # Built from their src alone, beside the other parts they are built with.
  fulfilments = builtins.listToAttrs (map
    (name: { inherit name; value.sources.reason = "Its src is all it is built from, beside the other parts it is built with."; })
    [ "licensure" "opt-env-conf" ]);
  policy = {
    # licensure's source is published with every release of it.
    distributedWithSource = true;
    allowedStaticLicenses = [
      "0BSD"
      "Apache-2.0"
      "BSD-2-Clause"
      "BSD-3-Clause"
      "BSD-4-Clause-UC"
      "Brian-Gladman-3-Clause"
      "bzip2-1.0.6"
      "CC0-1.0"
      "ISC"
      "MIT"
      "PostgreSQL"
      "publicDomain"
      "Zlib"
      "HPND-Markus-Kuhn"
      "Unlicense"
      "Unicode-3.0"
      "Unicode-DFS-2016"
      "WTFPL"
      # LLVM's exception, under which Rust's compiler_builtins holds code of
      # compiler-rt, waives what Apache-2.0 asks of compiled code.
      "Apache-2.0 WITH LLVM-exception"
      # The math library of FreeBSD in musl.
      "SunPro"
      # The tables of ELF relocations of LLVM in GHC's runtime system.
      "NCSA"
      # opt-env-conf, whose source comes along, as licensure's own does, to
      # relink it with.
      "LGPL-3.0-only"
      # The runtime of GCC, its start files and libgcc, which it compiles into
      # every program, with the code of others in it and in its runtime
      # libraries, each under a license or an exception that permits linking
      # it into anything.
      "BSL-1.0"
      "GPL-3.0-or-later WITH GCC-exception-3.1"
      "GPL-2.0-or-later WITH GCC-exception-2.0"
      # libgit2, which any program may link.
      "GPL-2.0-only WITH GCC-exception-2.0"
      "LGPL-2.1-or-later WITH GCC-exception-2.0"
      "LicenseRef-HP-SGI-STL"
      # The skeleton of Bison, which the parsers it generates carry, under an
      # exception that permits that.
      "GPL-3.0-or-later WITH Bison-exception-2.2"
    ];
    allowedDynamicLicenses = [
      "LGPL-2.0-or-later"
      "LGPL-2.1-only"
      "LGPL-2.1-or-later"
      "LGPL-3.0-or-later"
      "MPL-2.0"
      # curl's own permissive license.
      "curl"
      # numactl's library is LGPL-2.1, under the identifier nixpkgs uses for
      # it, and its programs, which are in the same output, so shipped, but
      # never loaded, are GPL-2.0-only.
      "LGPL-2.1"
      "GPL-2.0-only"
      # Permission notices without SPDX identifiers: the com_err of MIT's SIPB
      # in krb5, and Costello's Punycode code in libidn2.
      "LicenseRef-MIT-SIPB"
      "LicenseRef-Costello-Punycode"
      # The RC4 of Rensselaer Polytechnic Institute in krb5 states no
      # license; krb5 distributes it as part of itself.
      "LicenseRef-RPI-RC4"
    ];
  };
}
