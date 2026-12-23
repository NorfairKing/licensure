# What builds PostgreSQL's library, libpq, that puts nothing into it, which is
# what a program that talks to a database links.
let
  libpqTool = version: {
    versions = [ version ];
    # Other programs link against these too, such as OpenSSH against libedit,
    # which puts them in the runtime closure, where licensure finds how they
    # are used itself.
    onlyOutputs = [ ];
    use = {
      is = "none";
      reason = "None of its outputs is in the runtime closure, so only the builds of programs that are not distributed take it, such as that of libpq that postgresql-libpq-pkgconfig finds, which puts none of it into libpq.";
    };
  };
in
{
  c-ares = libpqTool "1.34.9";
  libedit = libpqTool "20260508-3.1";
  libev = libpqTool "4.33";
}
