#!/usr/bin/env bash
# Builds the component directory for this platform with the ghc and cabal on
# the PATH.
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: build-component.sh COMPONENT_DIRECTORY" >&2
  exit 1
fi
component_directory=$1

cd "$(dirname "$0")/.."
cabal update
cabal build --project-file=cabal.project.release exe:dpm-registry
executable=$(cabal list-bin --project-file=cabal.project.release exe:dpm-registry)

mkdir -p "$component_directory"
cp registry-component/LICENSE "$component_directory/"
case "$(uname -s)" in
  MINGW* | MSYS* | CYGWIN*)
    # dpm doesn't add .exe to the command path in component.yaml.
    cp "$executable" "$component_directory/dpm-registry.exe"
    sed 's#path: ./dpm-registry$#path: ./dpm-registry.exe#' registry-component/component.yaml \
      > "$component_directory/component.yaml"
    ;;
  Darwin)
    cp "$executable" "$component_directory/dpm-registry"
    strip "$component_directory/dpm-registry"
    cp registry-component/component.yaml "$component_directory/"
    ;;
  *)
    cp "$executable" "$component_directory/dpm-registry"
    cp registry-component/component.yaml "$component_directory/"
    ;;
esac
