# The sdk-catalog module: `sdk-catalog-entry`, which writes the SDK catalog
# entry of a damlc.
#
# The entry says which daml-prim and daml-stdlib a damlc produces, so that the
# server can tell the SDK packages of an uploaded DAR from packages that should
# not be in it. The packages differ between Daml-LF targets, so the script
# reads them out of a build at each target the damlc accepts.
{ pkgs }:

let
  sdk-catalog-entry = pkgs.writeShellApplication {
    name = "sdk-catalog-entry";

    meta = {
      description = "Write the SDK catalog entry of a damlc, with the SDK packages of each of its Daml-LF targets";
      mainProgram = "sdk-catalog-entry";
    };

    runtimeInputs = with pkgs; [
      coreutils
      dpm
      findutils
      git
      gnugrep
      gnused
      jq
    ];

    text = builtins.readFile ../../scripts/sdk-catalog/sdk-catalog-entry.sh;
  };
in
{
  packages = { inherit sdk-catalog-entry; };

  shell = {
    packages = [ sdk-catalog-entry ];

    hook = ''
      printf 'catalog:  sdk-catalog-entry COMPONENT   write the SDK catalog entry of a damlc component\n'
    '';
  };
}
