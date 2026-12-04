# What licensure's own release, and checks.known, accept.
{
  # Its author holds the copyright of these, so their licenses do not bind
  # licensure's release.
  isOurs = name: builtins.elem name [ "licensure" "licensure-known-check" "opt-env-conf" ];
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
    ];
    allowedDynamicLicenses = [
      "GPL-3.0-or-later WITH GCC-exception-3.1"
      "LGPL-2.0-or-later"
      "LGPL-2.1-only"
      "LGPL-2.1-or-later"
      "LGPL-3.0-or-later"
      "MPL-2.0"
    ];
  };
}
