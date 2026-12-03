# The second stage: what fulfils every obligation the first stage found, and
# so what a licences page lists, as licenses.json.
# The build fails on any obligation nothing fulfils, and on any fulfilment
# that fulfils nothing.
{ runCommand
, spdx-license-list-data
, licensure
}:
{
  # What the first stage built.
  obligations
  # How an obligation is fulfilled where licensure cannot tell, by part name:
  # which licence files make its notice, its notice outright, its sources
  # outright, and where the notices of the code it vendors are.
, fulfilments ? { }
  # How licensure knows the obligations of parts many users distribute are
  # fulfilled, for those that fulfilments does not name. [ref:Known]
, knownFulfilments ? (import ./known.nix).fulfilments
}:
let
  # A notice given outright as a file, by its store path.
  withTextPaths = builtins.mapAttrs
    (_: fulfilment: fulfilment // (if fulfilment ? text then { text = "${fulfilment.text}"; } else { }));
  # [check:ref FulfilmentsFormat]
  fulfilmentsJSON = builtins.toJSON {
    spdxDir = "${spdx-license-list-data.text}/text";
    parts = withTextPaths fulfilments;
    known = withTextPaths knownFulfilments;
  };
in
runCommand "licenses.json"
{
  nativeBuildInputs = [ licensure ];
  passAsFile = [ "fulfilments" ];
  fulfilments = fulfilmentsJSON;
} ''
  licensure fulfil \
    --obligations-file ${obligations} \
    --fulfilments-file "$fulfilmentsPath" \
    --sources-dir ${obligations.sources} \
    --out-file "$out"
''
