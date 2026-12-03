{ config, lib, ... }:

{
  name = "dpm-registry";
  src = ./.;

  haskell-nix = {
    options.shell.withHaddock = false;
    options.shell.tools.haskell-language-server = lib.mkDefault {
      src = fetchGit {
        url = "https://github.com/haskell/haskell-language-server.git";
        rev = "16bf0466293daabac6f216d2af7e5bccbb91fcc1";
      };
      cabalProjectLocal = ''
        package *
          ghc-options: ${lib.strings.concatStringsSep " " config.ghcOptions}
      '';
    };

    options.modules = [
      # crypton-x509-system has `extra-libraries: Crypt32`, but mingw-w64 has
      # libcrypt32.a, which the linker does not find for -lCrypt32 on a
      # case-sensitive file system. haskell.nix patches this, but for
      # crypton-x509-system 1.7 and later it refers to the patch file
      # without its .patch extension, so the evaluation fails.
      ({ config, pkgs, lib, ... }: {
        packages = lib.optionalAttrs
          (pkgs.stdenv.hostPlatform.isWindows && config.packages ? crypton-x509-system) {
            crypton-x509-system.patches = lib.mkForce [ ];
            crypton-x509-system.postPatch = ''
              substituteInPlace crypton-x509-system.cabal \
                --replace-fail 'extra-libraries: Crypt32' 'extra-libraries: crypt32'
            '';
          };
      })
    ];
  };

  shell.withHoogle = false;
}
