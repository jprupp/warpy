# The program that checks an OpenAPI file for the tests (OpenApiSpec):
# the script and the schemas of this folder, run by a Python that has the
# packages it imports. The flake of jprupp/haskoin builds it from this file, and
# so does testbed in Podman for the tests of Stack and Cabal.
{ lib, python3, runCommand, runtimeShell }:
let
  files = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.fileFilter (file: file.hasExt "py" || file.hasExt "json") ./.;
  };
  python = python3.withPackages (ps: [ ps.jsonschema ps.referencing ]);
in
runCommand "openapi-validator" { meta.mainProgram = "openapi-validator"; } ''
  mkdir -p "$out/bin"
  cat > "$out/bin/openapi-validator" <<EOF
  #!${runtimeShell}
  exec ${python}/bin/python3 -I ${files}/validate-openapi.py "\$@"
  EOF
  chmod +x "$out/bin/openapi-validator"
''
