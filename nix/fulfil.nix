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
}:
let
  # [check:ref FulfilmentsFormat]
  fulfilmentsJSON = builtins.toJSON {
    spdxDir = "${spdx-license-list-data.text}/text";
    parts = builtins.mapAttrs
      (_: fulfilment: fulfilment // (if fulfilment ? text then { text = "${fulfilment.text}"; } else { }))
      fulfilments;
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
