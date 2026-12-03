# The zot module: a local OCI registry, one instance per checkout.
{ pkgs }:

let
  lib = pkgs.lib;

  image = import ./image.nix;
  quadlet = import ./quadlet.nix { inherit image; };

  zotConfig = pkgs.writers.writeJSON "zot-config.json" (import ./config.nix);

  scripts = import ./scripts.nix {
    inherit
      pkgs
      lib
      zotConfig
      quadlet
      ;
  };
in
{
  packages = scripts // {
    inherit zotConfig;
  };

  shell = {
    packages =
      (lib.attrValues scripts)
      ++ (with pkgs; [
        # Registry clients. zot's own client, zli, is not in nixpkgs or in the
        # published image.
        oras
        skopeo

        curl
        jq
      ]);

    hook = ''
      eval "$(zot-env)" || true

      cat <<'BANNER'
      zot: this checkout's registry
        zot-up        start (or restart into the current config)
        zot-status    show its address, state and repositories
        zot-ls        list every instance on this machine
        zot-down      stop
      BANNER
    '';
  };
}
