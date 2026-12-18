# The registry-component module: the dpm component of the registry, built from this
# checkout's source.
#
# The command `registry-component-push` builds the executable dpm-registry
# with cabal, pushes the component to the repository registry-component of
# this checkout's zot when it changed, and updates the components: entry of a
# project to it.
#
# The packages `dpm-registry-component-<os>-<arch>` build the component for
# distribution. Their executables are statically linked and stripped: the
# Linux executables do not load shared libraries, and the Windows executables
# load only DLLs of Windows 10 and later.
{
  pkgs,
  haskellProject,
  # Where the source of the build is, for the relinking notes in NOTICES:
  # { url; revision; }.
  source,
}:

let
  lib = pkgs.lib;

  registry-component-push = pkgs.writeShellApplication {
    name = "registry-component-push";

    meta = {
      description = "Push the dpm component of the registry to this checkout's zot when it changed, and update a project to it";
      mainProgram = "registry-component-push";
    };

    # The script uses the dev shell's cabal and GHC, so it shares the build
    # with a manual `cabal build`.
    runtimeInputs = with pkgs; [
      coreutils
      curl
      dpm
      gnused
      jq
    ];

    text = ''
      : "''${ZOT_REGISTRY:?not set; enter the dev shell first}"
      : "''${REGISTRY_CHECKOUT:?not set; enter the dev shell first}"

      project=$(realpath "''${1:-$PWD}")
      if [ ! -f "$project/daml.yaml" ]; then
        echo "registry-component-push: $project does not have a daml.yaml" >&2
        exit 1
      fi
      if ! curl -fs -o /dev/null "http://$ZOT_REGISTRY/v2/"; then
        echo "registry-component-push: zot does not answer on $ZOT_REGISTRY; run zot-up" >&2
        exit 1
      fi

      # The executable loads shared libraries from the Nix store, so the
      # pushed component runs only on machines that have these store paths.
      cd "$REGISTRY_CHECKOUT"
      cabal build exe:dpm-registry

      # dpm publish component refuses a component directory without LICENSE.
      component_directory=$(mktemp -d)
      trap 'rm -rf "$component_directory"' EXIT
      install -m 755 "$(cabal list-bin exe:dpm-registry)" "$component_directory/dpm-registry"
      ${lib.getExe' pkgs.binutils-unwrapped "strip"} "$component_directory/dpm-registry"
      install -m 644 registry-component/component.yaml registry-component/LICENSE "$component_directory"

      # Push only when the files differ from the files of the version with the
      # tag dev. Each push records the digest of its files in an annotation
      # of the OCI index.
      files_digest=$(cd "$component_directory" && sha256sum dpm-registry component.yaml LICENSE | sha256sum | cut -d ' ' -f 1)
      pushed_digest=$(
        { curl -fs -H 'Accept: application/vnd.oci.image.index.v1+json' "http://$ZOT_REGISTRY/v2/registry-component/manifests/dev" || true; } |
          jq -r '.annotations["registry-component-push.files-sha256"] // empty'
      )
      if [ "$files_digest" != "$pushed_digest" ]; then
        # dpm does not pull a version of a component again when it has that
        # version in its cache, so each push gets a new prerelease version.
        cabal_version=$(sed -n 's/^version: *//p' registry-component/dpm-registry.cabal)
        version=$(printf '%s' "$cabal_version" | cut -d. -f1-3)-dev.$(date -u +%Y%m%d%H%M%S)

        # The zot of the checkout serves plain HTTP. dpm publish reads
        # --insecure, not DPM_INSECURE_REGISTRY.
        dpm publish component "oci://$ZOT_REGISTRY/registry-component:$version" \
          -p "linux/${pkgs.stdenv.hostPlatform.go.GOARCH}=$component_directory" \
          -a "registry-component-push.files-sha256=$files_digest" \
          --extra-tags dev --insecure
      fi

      # Use dpm add component, because dpm update fails on the DAR entries
      # with a digest that the registry plugin writes. It resolves dev with
      # --insecure and pulls the component with DPM_INSECURE_REGISTRY.
      cd "$project"
      DPM_INSECURE_REGISTRY=true dpm add component "oci://$ZOT_REGISTRY/registry-component:dev" --insecure
    '';
  };

  # Build the Windows GHC with the native bignum backend instead of gmp, so
  # that dpm-registry.exe can be linked statically. The default GHC of
  # haskell.nix compiles ghc-internal against the gmp.h of the gmp DLL, so
  # ghc-internal refers to __imp_ symbols, which libgmp.a does not define.
  # The Linux executables link gmp and libnuma statically, under the LGPL:
  # NOTICES tells users how to relink them.
  windowsCompiler =
    final: prev:
    lib.optionalAttrs prev.stdenv.targetPlatform.isWindows {
      haskell-nix = prev.haskell-nix // {
        compiler = prev.haskell-nix.compiler // {
          ghc9141 = prev.haskell-nix.compiler.ghc9141.override { enableNativeBignum = true; };
        };
      };
    };

  # Link dpm-registry without the unreferenced sections, and strip it.
  # haskell.nix already links musl executables statically, so only Windows
  # gets -static.
  staticLinking =
    { pkgs, lib, ... }:
    let
      hostPlatform = pkgs.stdenv.hostPlatform;
      # The libffi of the mingw-w64 package set has only the DLL.
      staticLibffi = pkgs.libffi.overrideAttrs { dontDisableStatic = true; };
    in
    {
      packages.dpm-registry.components.exes.dpm-registry.ghcOptions =
        lib.mkIf (hostPlatform.isWindows || hostPlatform.isMusl) (
          [
            "-optl-Wl,--gc-sections"
            "-optl-s"
          ]
          ++ lib.optionals hostPlatform.isWindows [
            "-optl-static"
            "-optl-L${staticLibffi}/lib"
          ]
        );
    };

  distributionProject = haskellProject.override (
    { config, ... }:
    {
      haskell-nix.nixpkgsArgs =
        let
          defaults = config.haskell-nix.input.nixpkgsArgs;
        in
        defaults // { overlays = defaults.overlays ++ [ windowsCompiler ]; };

      # haskell.nix compiles packages with split sections only on Linux. It
      # ignores the `split-sections` field of cabal.project, but it passes
      # `ghc-options` on to GHC.
      cabalProjectLocal = ''
        if os(windows)
          package *
            ghc-options: -split-sections
      '';

      haskell-nix.options.modules = [ staticLinking ];
    }
  );

  componentDirectory =
    { platform, crossPlatform }:
    let
      # dpm does not add .exe to the command path in component.yaml.
      suffix = lib.optionalString (lib.hasPrefix "windows-" platform) ".exe";
      project = distributionProject.projectCross.${crossPlatform};
      dpm-registry = project.hsPkgs.dpm-registry.components.exes.dpm-registry;
      notices = import ./notices {
        inherit
          pkgs
          project
          platform
          source
          ;
      };
    in
    # The passthru attribute notices builds NOTICES without the executable.
    pkgs.runCommand "dpm-registry-component-${platform}" { passthru = { inherit notices; }; } ''
      mkdir -p $out
      install -m 755 ${dpm-registry}/bin/dpm-registry${suffix} $out/dpm-registry${suffix}
      sed 's#path: ./dpm-registry$#path: ./dpm-registry${suffix}#' ${../../registry-component/component.yaml} > $out/component.yaml
      install -m 644 ${../../registry-component/LICENSE} $out/LICENSE
      install -m 644 ${notices} $out/NOTICES
    '';

  # haskell.nix cross-compiles to Windows only from x86_64-linux.
  distributionPackages = lib.optionalAttrs (pkgs.stdenv.buildPlatform.system == "x86_64-linux") {
    dpm-registry-component-linux-amd64 = componentDirectory {
      platform = "linux-amd64";
      crossPlatform = "musl64";
    };
    dpm-registry-component-windows-amd64 = componentDirectory {
      platform = "windows-amd64";
      crossPlatform = "ucrt64";
    };
  };
in
{
  packages = {
    inherit registry-component-push;
    # The plugin executable of this checkout, for a flake that publishes the
    # component itself instead of taking a distribution package.
    inherit (haskellProject.hsPkgs.dpm-registry.components.exes) dpm-registry;
  }
  // distributionPackages;

  shell = {
    # The component signs uploads with gpg, checks signatures with gpgv and
    # checks the identity repository with gittuf.
    packages = [
      registry-component-push
      pkgs.gittuf
      pkgs.gnupg
    ];

    hook = ''
      printf 'component:  registry-component-push [PROJECT]   push the dpm component when it changed, and update PROJECT (default: the current directory) to it\n'
    '';
  };
}
