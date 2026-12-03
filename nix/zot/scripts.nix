# The per-checkout zot-* commands.
#
# writeShellApplication exports the values from Nix as environment variables at
# the start of each script, so the commands do not evaluate the flake at run
# time. An evaluation makes a command slower, and in a checkout that is not a
# git work tree, it copies the whole directory, including .zot/storage, into
# the store.
{
  pkgs,
  lib,
  zotConfig,
  quadlet,
}:

let
  descriptions = {
    zot-up = "Start this checkout's zot registry, or restart it into the current config";
    zot-down = "Stop this checkout's zot registry, keeping its data";
    zot-status = "Show the address, state and repositories of this checkout's zot registry";
    zot-logs = "Follow this checkout's registry log";
    zot-destroy = "Remove this checkout's instance, optionally purging its data";
    zot-ls = "List every zot instance on this machine";
    zot-env = "Print this checkout's registry environment as shell exports";
    zot-pin = "Re-resolve the image tag in nix/zot/image.nix to a digest";
  };

  mkScript =
    name: description:
    pkgs.writeShellApplication {
      inherit name;

      meta = {
        inherit description;
        mainProgram = name;
      };

      runtimeInputs = with pkgs; [
        coreutils
        curl
        git
        gnused
        jq
        podman
        skopeo
        systemd
      ];

      runtimeEnv = {
        ZOT_CONFIG_PATH = "${zotConfig}";
        ZOT_IMAGE_REF = quadlet.imageRef;
        ZOT_IMAGE_UNIT_NAME = quadlet.imageUnitName;
        ZOT_IMAGE_UNIT_FILE = "${pkgs.writeText "zot-image.unit" quadlet.imageUnit}";
        ZOT_CONTAINER_UNIT_TEMPLATE = "${pkgs.writeText "zot-container.unit.in" quadlet.containerUnit}";
      };

      text =
        builtins.readFile ../../scripts/zot/lib.sh
        + builtins.readFile (../../scripts/zot + "/${name}.sh");
    };
in
lib.mapAttrs mkScript descriptions
