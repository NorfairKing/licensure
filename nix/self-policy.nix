# What licensure's own release does, which licensure's checks reuse as a
# distributor's.
{
  # Both are written by licensure's author, so they are ours, and their
  # dependencies count as what licensure's release distributes.
  ours.packages = [ "licensure" "opt-env-conf" ];
  # licensure is distributed to whoever installs it, and its source is
  # published with every release of it.
  audiences.users = {
    ourSource = true;
    advertising = false;
    userProduct = false;
  };
}
