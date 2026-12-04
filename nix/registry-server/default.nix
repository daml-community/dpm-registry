# The package dpm-registry-server is the server for deployment.
#
# registry-server-up builds this checkout's registry server and runs it as a
# systemd user service. registry-server-down stops it.
{ pkgs, haskellProject }:

let
  # The server runs dpm for damlc inspect-dar and upgrade-check, which is a
  # Java component, git and gittuf to sync the identity repository, gpg and
  # gpgv to check signatures, and timeout to stop a hanging upgrade check.
  # damlc starts through an sh script that runs coreutils, so it needs sh.
  dpm-registry-server =
    let
      unwrappedServer = haskellProject.hsPkgs.dpm-registry-server.components.exes.dpm-registry-server;
      jdk = pkgs.jdk21_headless;
    in
    pkgs.runCommand "dpm-registry-server"
      {
        nativeBuildInputs = [ pkgs.makeWrapper ];
        meta.mainProgram = "dpm-registry-server";
      }
      ''
        makeWrapper ${unwrappedServer}/bin/dpm-registry-server $out/bin/dpm-registry-server \
          --prefix PATH : ${
            pkgs.lib.makeBinPath (
              with pkgs;
              [
                bash
                coreutils
                dpm
                git
                gittuf
                gnupg
                jdk
              ]
            )
          } \
          --set-default JAVA_HOME ${jdk.home}
      '';

  # All checkouts use one unit name, because the config that
  # registry-server-up writes doesn't set a port, so every server listens on
  # port 8080.
  unitName = "dpm-registry-server";

  registry-server-up = pkgs.writeShellApplication {
    name = "registry-server-up";

    meta = {
      description = "Build the registry server from this checkout and run it on 127.0.0.1:8080";
      mainProgram = "registry-server-up";
    };

    # The script uses the dev shell's cabal and GHC, so it shares the build
    # with a manual `cabal build`.
    runtimeInputs = with pkgs; [
      coreutils
      curl
      git
      gittuf
      gnupg
      jq
      systemd
    ];

    text = builtins.readFile ../../scripts/zot/lib.sh + ''
      : "''${ZOT_PORT:?not set; enter the dev shell first}"
      identity_repository_url=''${IDENTITY_REPOSITORY_URL:-https://github.com/daml-community/dpm-identity.git}
      identity_repository_public_url=''${IDENTITY_REPOSITORY_PUBLIC_URL:-https://github.com/daml-community/dpm-identity.git}

      root=$(zot_root)
      cd "$root"

      cabal build exe:dpm-registry-server
      binary=$(cabal list-bin exe:dpm-registry-server)

      # The server writes its index file and its clone of the identity
      # repository to its working directory.
      mkdir -p "$root/.registry-server"

      # REGISTRY_PUBLISHERS lists the identities that can upload, separated
      # by spaces. REGISTRY_CATEGORIES is separated by commas, because a
      # category can contain spaces.
      config_path="$root/.registry-server/config.json"
      jq -n --argjson port "$ZOT_PORT" --arg identityRepository "$identity_repository_url" \
        --arg identityRepositoryPublicUrl "$identity_repository_public_url" \
        --arg publishers "''${REGISTRY_PUBLISHERS:-}" \
        --arg categories "''${REGISTRY_CATEGORIES:-}" \
        --slurpfile sdkCatalog "$root/registry-server/sdk-catalog.json" \
        '{"oci-registry": {"scheme": "http", "host": "127.0.0.1", "port": $port}, "public-url": "http://127.0.0.1:8080", "identity-repository-fetch-url": $identityRepository, "identity-repository-public-url": $identityRepositoryPublicUrl, "publishers": ($publishers | split(" ") | map(select(. != ""))), "categories": ($categories | split(",") | map(trim | select(. != ""))), "sdk-catalog": $sdkCatalog[0]}' \
        > "$config_path"

      # This also stops the server of any other checkout.
      systemctl --user stop ${unitName}.service 2>/dev/null || true

      # Without this check, the health check on /v1/index can get its response
      # from a server that runs outside systemd, for example from
      # `cabal run dpm-registry-server`.
      if zot_port_is_open 127.0.0.1 8080; then
        echo "registry-server: another process listens on 127.0.0.1:8080" >&2
        exit 1
      fi

      # --collect unloads the unit also when the server fails, so the next
      # systemd-run can use the unit name again. The server runs dpm from the
      # dev shell and the tools of runtimeInputs, so the unit gets this
      # script's PATH.
      systemd-run --user --collect --unit=${unitName} \
        --working-directory="$root/.registry-server" \
        --setenv=PATH="$PATH" \
        "$binary" "$config_path"

      zot_wait_for_http http://127.0.0.1:8080/v1/index ${unitName}.service 10

      echo "registry-server: http://127.0.0.1:8080"
      echo "registry-server:   index  $root/.registry-server/index.json"
      echo "registry-server:   logs   journalctl --user -u ${unitName} -f"
    '';
  };

  registry-server-down = pkgs.writeShellApplication {
    name = "registry-server-down";

    meta = {
      description = "Stop the registry server, keeping its index file";
      mainProgram = "registry-server-down";
    };

    runtimeInputs = with pkgs; [ systemd ];

    # systemd unloads the transient unit when the server stops, so is-active
    # also covers a unit that isn't loaded.
    text = ''
      if ! systemctl --user is-active --quiet ${unitName}.service; then
        echo "registry-server: not running"
        exit 0
      fi
      systemctl --user stop ${unitName}.service
      echo "registry-server: stopped"
    '';
  };
in
{
  packages = { inherit dpm-registry-server registry-server-up registry-server-down; };

  shell = {
    packages = [
      registry-server-up
      registry-server-down
    ];

    hook = ''
      printf 'registry-server:  registry-server-up     build and run the registry server on 127.0.0.1:8080\n'
      printf '                  registry-server-down   stop it\n'
    '';
  };
}
