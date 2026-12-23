# An attribute set, unchanged, if it holds only the keys given, and otherwise
# a failure that names where and what, so that a misspelt key fails rather
# than being silently ignored.
where: keys: set:
let
  unknown = builtins.filter (key: !(builtins.elem key keys)) (builtins.attrNames set);
in
if unknown == [ ] then set
else throw "licensure: ${where}: unknown ${if builtins.length unknown == 1 then "key" else "keys"} ${builtins.concatStringsSep ", " unknown}; the keys it takes are ${builtins.concatStringsSep ", " keys}"
