# The publish-dar module: dpm-registry-publish-dar, a command that uploads a
# DAR to a registry server without a project. It is not part of the dpm
# component.
#
# The package does not include dpm or gpg: the command runs the dpm (for
# `dpm damlc inspect-dar`) and the gpg of the user's environment, so that it
# uses the user's dpm installation and keyring.
{ haskellProject }:

let
  dpm-registry-publish-dar = haskellProject.hsPkgs.dpm-registry.components.exes.dpm-registry-publish-dar;
in
{
  packages = { inherit dpm-registry-publish-dar; };

  shell = {
    packages = [ ];

    hook = ''
      printf 'publish-dar:  cabal run exe:dpm-registry-publish-dar -- --url URL --license FILE --sdk-version VERSION DAR METADATA   upload a DAR without a project\n'
    '';
  };
}
