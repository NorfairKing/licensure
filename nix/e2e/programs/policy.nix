# What a distributor of the programs in these tests accepts.
(import ../../self-policy.nix).policy // {
  # An assumption of these checks, not a fact about the programs: several of
  # them, or libraries of their author's they hold, declare no license, so
  # what is theirs counts as proprietary, and the LGPL of the libraries they
  # link asks that its terms permit modifying it and reverse engineering it.
  # The checks take a distributor whose terms do, so that the rest of what
  # licensure says of them is checked.
  declared.modificationPermitted = "Assumed by licensure's checks: the distributor's terms permit modifying these programs for one's own use, and reverse engineering them to debug that.";
}
