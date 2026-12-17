# What builds PostgreSQL's library, libpq, that puts nothing into it, which is
# what a program that talks to a database links.
let
  libpqTool = version: {
    versions = [ version ];
    use = {
      is = "none";
      reason = "Only the build of libpq that postgresql-libpq-pkgconfig finds takes it, and that puts none of it into libpq.";
    };
  };
in
{
  c-ares = libpqTool "1.34.9";
  libedit = libpqTool "20260508-3.1";
  libev = libpqTool "4.33";
}
