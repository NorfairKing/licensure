{
  Algorithm-Diff.notice = {
    text = ./notices/Algorithm-Diff.txt;
    reason = "No root file states its copyright or license; the text is the LICENSE section of the POD of lib/Algorithm/Diff.pm.";
  };
  App-Sqitch.notice = {
    files = [ "LICENSE.md" ];
    excludedFiles = [ "LICENSE" ];
    reason = "LICENSE is the same MIT license with the same holders, as generated for its CPAN release.";
  };
  Class-Data-Inheritable.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT and LICENSE section, which no license file does.";
  };
  Class-Singleton.notice = {
    files = [ "README" "LICENCE" "Artistic" "Copying" ];
    reason = "README holds its copyright lines, LICENCE the choice of the GPL 1 or later or the Artistic License, and Artistic and Copying the texts of those two.";
  };
  Clone.notice = {
    files = [ "README.md" ];
    reason = "Its README.md holds its COPYRIGHT section, which no license file does.";
  };
  Clone-Choose.notice = {
    files = [ "README.md" ];
    reason = "Its README.md holds its LICENSE AND COPYRIGHT section, which no license file does.";
  };
  Config-GitLike.notice = {
    text = ./notices/Config-GitLike.txt;
    reason = "No root file states its copyright or license; the text is the COPYRIGHT and LICENSE sections of the POD of lib/Config/GitLike.pm.";
  };
  DBD-Pg.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT and LICENSE INFORMATION sections; the license texts it points to are under LICENSES/, not at the root.";
  };
  DateTime-Locale.notice = {
    files = [ "LICENSE" ];
    excludedFiles = [ "LICENSE.cldr" ];
    reason = "LICENSE.cldr is the license of the CLDR data it holds, given as the notice of that vendored code.";
  };
  Encode-Locale.notice = {
    files = [ "README" ];
    reason = "Its README holds its copyright line and license statement, which no license file does.";
  };
  Exporter-Tiny.notice = {
    files = [ "LICENSE" ];
    excludedFiles = [ "COPYRIGHT" ];
    reason = "COPYRIGHT names only Toby Inkster, under the terms of LICENSE, for every installed module; its other entries are tests, inc/ and build files, none installed.";
  };
  Hash-Merge.notice = {
    files = [ "README.md" ];
    reason = "Its README.md holds its COPYRIGHT section, which no license file does.";
  };
  IO-Pager.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT AND LICENSE section, which no license file does.";
  };
  IPC-Run3.notice = {
    text = ./notices/IPC-Run3.txt;
    reason = "Its root LICENSE states the license but no root file holds its copyright line; the text is the COPYRIGHT and LICENSE sections of the POD of lib/IPC/Run3.pm.";
  };
  Module-Runtime.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT and LICENSE sections, which no license file does.";
  };
  MooX-Types-MooseLike.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT and LICENSE sections, which no license file does.";
  };
  Pod-Parser.notice = {
    files = [ "README" ];
    reason = "Its README holds its copyright and license statement, which no license file does.";
  };
  String-ShellQuote.notice = {
    files = [ "README" ];
    reason = "Its README holds its copyright and license statement, which no license file does.";
  };
  Sub-Identify.notice = {
    text = ./notices/Sub-Identify.txt;
    reason = "No root file states its copyright or license; the text is the LICENSE section of the POD of lib/Sub/Identify.pm.";
  };
  TermReadKey.notice = {
    files = [ "README" ];
    reason = "Its README holds its copyright lines and its dual license, which no license file does.";
  };
  Test-Dir.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT AND LICENSE section, which no license file does.";
  };
  Test-Exception.notice = {
    text = ./notices/Test-Exception.txt;
    reason = "No root file states its copyright or license; the text is the LICENCE section of the POD of lib/Test/Exception.pm.";
  };
  Test-Warn.notice = {
    files = [ "README" ];
    reason = "Its README holds its COPYRIGHT AND LICENSE section, which no license file does.";
  };
  Type-Tiny.notice = {
    files = [ "LICENSE" "COPYRIGHT" ];
    reason = "COPYRIGHT names holders other than Toby Inkster of installed modules, such as Graham Knop of lib/Type/Tiny/_HalfOp.pm, under the terms of LICENSE.";
  };
  URI-Nested.notice = {
    files = [ "README.md" ];
    reason = "Its README.md holds its Copyright and Licence section, which no license file does.";
  };
  URI-db.notice = {
    files = [ "README" ];
    reason = "Its README holds its Copyright and Licence section, which no license file does; README.md is the same text.";
  };
  acl.notice = {
    files = [ "doc/COPYING" "doc/COPYING.LGPL" ];
    reason = "Its license files are under doc/, not at the root: doc/COPYING says what is under the GPL 2 and holds its text, and doc/COPYING.LGPL is the LGPL 2.1.";
  };
  attr.notice = {
    files = [ "doc/COPYING" "doc/COPYING.LGPL" ];
    reason = "Its license files are under doc/, not at the root: doc/COPYING says what is under the GPL 2 and holds its text, and doc/COPYING.LGPL is the LGPL 2.1.";
  };
  audit.notice = {
    files = [ "COPYING" "COPYING.LIB" ];
    reason = "Its libraries, in its lib output, are under the LGPL 2.1 of COPYING.LIB, and its programs, in its bin output, under the GPL 2 of COPYING.";
  };
  libbsd.notice = {
    files = [ "COPYING" ];
    reason = "COPYING holds the copyright lines and license texts of all its files, by file.";
  };
  libcap-ng.notice = {
    files = [ "COPYING" "COPYING.LIB" ];
    reason = "Its libraries are under the LGPL 2.1 of COPYING.LIB, and its programs pscap, filecap and netcap, in the same output, under the GPL 2 of COPYING.";
  };
  libmd.notice = {
    files = [ "COPYING" ];
    reason = "COPYING holds the copyright lines and license texts of all its files, by file.";
  };
  libxcrypt.notice = {
    files = [ "COPYING.LIB" "LICENSING" ];
    reason = "COPYING.LIB is its overall license, the LGPL 2.1 or later, and LICENSING lists the holders and licenses of its files.";
  };
  lz4.notice = {
    text = ./notices/lz4.txt;
    reason = "Its root LICENSE only says which licenses its directories use; the text is that, then lib/LICENSE for its library, the header of programs/lz4cli.c for its programs, and programs/COPYING.";
  };
  namespace-clean.notice = {
    text = ./notices/namespace-clean.txt;
    reason = "No root file states its copyright or license; the text is the COPYRIGHT AND LICENSE section of the POD of lib/namespace/clean.pm, with the AUTHORS it refers to.";
  };
  sqitch-pg.notice = {
    text = ./notices/sqitch-pg.txt;
    reason = "Its source is the installed App-Sqitch, with no license file at its root; the text is the License section of the POD of its App/Sqitch.pm.";
  };
  systemd-minimal-libs.notice = {
    files = [ "LICENSE.LGPL2.1" ];
    excludedFiles = [ "LICENSE.GPL2" ];
    reason = "It holds only libsystemd and libudev, under the LGPL 2.1 or later; LICENSE.GPL2 is that of the udev programs, which it does not hold.";
  };
  tcb.notice = {
    text = ./notices/tcb.txt;
    reason = "Its LICENSE mixes UTF-8 with an ISO-8859-2 byte; the text is that file with Jan Rękorajski's name transcribed to UTF-8.";
  };
  util-linux.notice = {
    files = [ "README.licensing" "COPYING" ];
    reason = "README.licensing lists the licenses of its code and COPYING is the GPL 2 or later, the default for code with no license of its own.";
  };
}
