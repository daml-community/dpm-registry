# `pkgs.dpm` comes from the nix-dpm overlay. It fetches the release bundle of
# the official installer with a fixed version and a hash per platform.
#
# To update dpm: `nix flake update nix-dpm`. A daily job of nix-dpm updates it
# to the latest release.
#
# The hook makes dpm use the local zot instead of Google Artifact Registry.
{ pkgs }:

{
  packages.dpm = pkgs.dpm;

  shell = {
    packages = [
      pkgs.dpm
      pkgs.jdk21_headless
    ];

    # The dev shell joins the hooks of the modules in an order that a hook must
    # not depend on, so run zot-env here instead of reading the ZOT_* variables
    # that the zot hook exports. zot-env only reads state, so it can run twice.
    hook = ''
      dpm bootstrap "${pkgs.dpm}" 2>&1 | grep -v -e 'already exists' -e 'add.*to your PATH' -e '^$' >&2
      printf 'dpm: %s (dpm --help)\n' "${pkgs.dpm.version}"

      # dpm sets DPM_BIN_PATH to $DPM_HOME/bin plus its own file name, which
      # in the Nix store is a hash, so run the dpm that bootstrap links in
      # $DPM_HOME/bin.
      dpm_bin_directory="''${DPM_HOME:-$HOME/.dpm}/bin"
      export PATH="$dpm_bin_directory:$PATH"
      # bootstrap doesn't replace the link when an installed SDK is newer.
      if ! cmp -s "$(readlink -f "$dpm_bin_directory/dpm")" "$(readlink -f "${pkgs.dpm}/bin/dpm")"; then
        printf 'dpm: warning: %s/dpm is not the dpm of SDK %s, because an installed SDK is newer\n' "$dpm_bin_directory" "${pkgs.dpm.version}" >&2
      fi

      eval "$(zot-env)" || true
      if [ -n "''${ZOT_REGISTRY:-}" ]; then
        # dpm requests <registry>/<repository>, so with
        # <host>/da-images/public as the registry, the repository paths of
        # its requests are the upstream paths.
        export DPM_REGISTRY="$ZOT_REGISTRY/da-images/public"

        # The local registry serves plain HTTP on the loopback interface.
        # DPM_INSECURE_REGISTRY applies to every dpm command except
        # `dpm login`, which does not have an insecure option and always uses
        # HTTPS. The mirror does not need a login.
        export DPM_INSECURE_REGISTRY=true

        printf '  registry    %s (mirrored, on-demand)\n' "$DPM_REGISTRY"
      else
        printf '  registry    upstream (zot unavailable)\n'
      fi
    '';
  };
}
