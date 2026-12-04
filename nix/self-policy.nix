# What licensure's own release, and checks.known, accept.
{
  # Its author holds the copyright of these, so their licenses do not bind
  # licensure's release.
  isOurs = name: builtins.elem name [ "licensure" "licensure-known-check" "licensure-known-tools" "opt-env-conf" ];
  policy = {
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
      # The runtime of GCC, its start files and libgcc, which it compiles into
      # every program, with the code of others in it and in its runtime
      # libraries, each under a license or an exception that permits linking
      # it into anything.
      "BSL-1.0"
      "GPL-3.0-or-later WITH GCC-exception-3.1"
      "GPL-2.0-or-later WITH GCC-exception-2.0"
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
