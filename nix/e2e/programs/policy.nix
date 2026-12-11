# What a distributor of the programs in these tests accepts.
(import ../../self-policy.nix).policy // {
  # Several of these programs, or libraries of their author's they hold,
  # declare no license, so what is theirs counts as proprietary, and the LGPL
  # of the libraries they link asks what its terms permit.
  declared.modificationPermitted = "The distributor these programs are checked for offers them under terms that permit modifying them for one's own use, and reverse engineering them to debug that.";
}
