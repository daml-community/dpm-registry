{
  description = "A package registry for Daml";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";

    nix-haskell.url = "git+https://github.com/reflex-frp/nix-haskell?submodules=1";
    nix-haskell.inputs.haskell-nix.url = "github:ican-group/haskell.nix";

    # dpm packaged from Digital Asset's official release bundle, pinned by hash.
    # Only its overlay is used, so Nix does not import nixpkgs a second time for
    # nix-dpm's package outputs.
    nix-dpm.url = "github:0xsend/nix-dpm";
    nix-dpm.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      nix-dpm,
      nix-haskell,
      ...
    }:
    let
      lib = nixpkgs.lib;

      # Where the source of a build is, for the NOTICES of the component,
      # which tell how to relink its LGPL libraries. A build from a checkout
      # with uncommitted changes has a revision that ends with -dirty.
      source = {
        url = "https://github.com/daml-community/dpm-registry";
        revision = self.rev or self.dirtyRev or "unknown";
      };

      # Linux only: the zot commands use podman quadlets and systemd user units.
      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];

      forAllSystems =
        outputsFor:
        lib.genAttrs systems (
          system:
          outputsFor (
            import nixpkgs {
              inherit system;
              overlays = [
                nix-dpm.overlays.default
                (import ./nix/gittuf.nix)
              ];
            }
          )
        );

      # Every module returns { packages, shell }. To add one, put it here.
      modulesFor =
        pkgs:
        let
          haskellProject =
            (import ./default.nix {
              system = pkgs.stdenv.hostPlatform.system;
              inputs = { inherit nix-haskell; };
            }).haskell-nix;
        in
        {
          zot = import ./nix/zot { inherit pkgs; };
          registry-server = import ./nix/registry-server { inherit pkgs haskellProject; };
          dpm = import ./nix/dpm { inherit pkgs; };
          registry-component = import ./nix/registry-component { inherit pkgs haskellProject source; };
          publish-dar = import ./nix/publish-dar { inherit haskellProject; };
          sdk-catalog = import ./nix/sdk-catalog { inherit pkgs; };
        };

      # Merge one field across all modules.
      collect =
        modules: field: lib.foldl' (merged: module: merged // module.${field}) { } (lib.attrValues modules);
    in
    {
      packages = forAllSystems (
        pkgs:
        let
          modules = modulesFor pkgs;
        in
        (collect modules "packages") // { default = modules.zot.packages.zot-up; }
      );

      devShells = forAllSystems (
        pkgs:
        let
          modules = lib.attrValues (modulesFor pkgs);
          haskellShell = import ./shell.nix {
            system = pkgs.stdenv.hostPlatform.system;
            inputs = { inherit nix-haskell; };
          };
        in
        {
          default = pkgs.mkShell {
            name = "dpm-registry";
            inputsFrom = [ haskellShell ];
            packages =
              lib.concatMap (module: module.shell.packages) modules
              ++ [ pkgs.git ];
            # Set REGISTRY_CHECKOUT before the modules' hooks, because zot-env
            # reads it.
            shellHook =
              ''
                source ${./scripts/zot/lib.sh}
                if REGISTRY_CHECKOUT=$(zot_root); then
                  export REGISTRY_CHECKOUT
                else
                  printf 'warning: the commands of the dev shell will fail\n' >&2
                fi
              ''
              + lib.concatMapStringsSep "\n" (module: module.shell.hook) modules;
          };
        }
      );
    };
  nixConfig = {
    extra-substituters = [
      "https://cache.nixos.org"
      "https://nixcache.reflex-frp.org"
      "https://cache.iog.io"
    ];
    extra-trusted-public-keys = [
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "ryantrinkle.com-1:JJiAKaRv9mWgpVAz8dwewnZe0AzzEAzPkagE9SP5NWI=" # reflex-frp
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
    allow-import-from-derivation = "true";
  };
}
