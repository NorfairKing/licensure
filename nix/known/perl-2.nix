{
  IPC-Run3 = {
    versions = [ "0.048" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  IPC-System-Simple = {
    versions = [ "1.30" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  List-MoreUtils = {
    versions = [ "0.430" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests; inc/ holds Config::AutoConf and Capture::Tiny copies, which only run to build it, and its installed output holds only its own modules.";
    };
  };
  MIME-Base32 = {
    versions = [ "1.303" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  MRO-Compat = {
    versions = [ "0.15" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Module-Build = {
    versions = [ "0.4234" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests; inc/ holds Module::Metadata and Perl::OSType, which only bootstrap its build, t/bundled holds test fixtures, and none of them is in its installed output.";
    };
  };
  Module-Implementation = {
    versions = [ "0.09" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Module-Runtime = {
    versions = [ "0.016" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Moo = {
    versions = [ "2.005005" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  MooX-Types-MooseLike = {
    versions = [ "0.29" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Package-Stash = {
    versions = [ "0.40" ];
    vendored = {
      code = [
        { name = "Package::Stash::PP from Class::MOP::Package"; licenses = [ "Artistic-1.0-Perl" ]; inPartLicenseFiles = true; }
      ];
      reason = "Package::Stash::PP is, as its AUTHOR section says, mostly copied from Class::MOP::Package; inc/ExtUtils/HasCompiler.pm only runs to build it, and nothing else is of another project.";
    };
  };
  Params-Util = {
    versions = [ "1.102" ];
    vendored = {
      code = [ ];
      reason = "Its Util.xs does not include ppport.h, so the generated copy at the root of its source is not compiled into Util.so, and inc/ holds only Config::AutoConf and Capture::Tiny copies that run to build it.";
    };
  };
  Params-ValidationCompiler = {
    versions = [ "0.31" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Path-Class = {
    versions = [ "0.37" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Pod-Parser = {
    versions = [ "1.66" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Return-MultiLevel = {
    versions = [ "0.08" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Role-Tiny = {
    versions = [ "2.002004" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests; the comment on its module-state constants says the idea is taken from Module::Runtime, but they are its own three version-test one-liners, so none of that code is declared.";
    };
  };
  SUPER = {
    versions = [ "1.20190531" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Specio = {
    versions = [ "0.48" ];
    vendored = {
      code = [
        { name = "is_class_loaded of Types::Standard"; licenses = [ "Artistic-1.0-Perl" ]; spdxTexts = [ "Artistic-1.0-Perl" ]; }
      ];
      reason = "Only the is_class_loaded of Specio::Helpers, which its comment says is borrowed from Types::Standard, is substantive code of another project; the one-line _STRING borrowed from Params::Util and the four-line re::is_regexp fallback borrowed from Type::Tiny are left out as idioms too small to carry a notice.";
    };
  };
  String-Formatter = {
    versions = [ "1.235" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  String-ShellQuote = {
    versions = [ "1.04" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Sub-Exporter = {
    versions = [ "0.990" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Sub-Exporter-Progressive = {
    versions = [ "0.001013" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Sub-Install = {
    versions = [ "0.929" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Sub-Quote = {
    versions = [ "2.006008" ];
    vendored = {
      code = [ ];
      reason = "Its source holds only its own modules and tests, with no code of other projects, and its installed output holds only its own modules.";
    };
  };
  Sub-Identify = {
    versions = [ "0.14" ];
    vendored = {
      code = [
        { name = "ppport.h of Devel::PPPort"; licenses = [ "Artistic-1.0-Perl" ]; noticeFiles = [ "ppport.h" ]; }
      ];
      reason = "Only ppport.h, generated by Devel::PPPort, is of another project, as its header shows and Identify.xs including it.";
    };
  };
  PerlIO-utf8_strict = {
    versions = [ "0.010" ];
    vendored = {
      code = [
        { name = "ppport.h of Devel::PPPort"; licenses = [ "Artistic-1.0-Perl" ]; noticeFiles = [ "ppport.h" ]; }
      ];
      reason = "Only ppport.h, generated by Devel::PPPort, is of another project, as its header shows and utf8_strict.xs including it.";
    };
  };
  List-MoreUtils-XS = {
    versions = [ "0.430" ];
    vendored = {
      code = [
        {
          name = "ppport.h of Devel::PPPort";
          licenses = [ "Artistic-1.0-Perl" ];
          licenseFiles = [ "ARTISTIC-1.0" ];
          noticeFiles = [ "ppport.h" ];
        }
        { name = "multicall.h of Perl"; licenses = [ "Artistic-1.0-Perl" ]; licenseFiles = [ "ARTISTIC-1.0" ]; }
        { name = "qsort of FreeBSD"; licenses = [ "BSD-3-Clause" ]; noticeFiles = [ "XS.xs" ]; }
      ];
      reason = "XS.xs includes ppport.h and multicall.h and holds FreeBSD's qsort under its Regents of the University of California header, and inc/ holds only copies that run to build it.";
    };
  };
}
