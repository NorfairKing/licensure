# What licensure's own release, and checks.known, do and declare.
{
  # Built from this repository and its author's own libraries, so what they
  # are built with is licensure's release to account for.
  isOurs = name: builtins.elem name [ "licensure" "licensure-known-check" "licensure-known-rust" "licensure-known-tools" "opt-env-conf" ];
  # opt-env-conf is under the LGPL, which asks for its source, and is built
  # from its src alone, beside the other parts it is built with.
  fulfilments.opt-env-conf.sources.reason = "Its src is all it is built from, beside the other parts it is built with.";
  # licensure is distributed to whoever installs it, and its source is
  # published with every release of it.
  policy.audiences.users = {
    binaries = true;
    ourSource = true;
  };
}
