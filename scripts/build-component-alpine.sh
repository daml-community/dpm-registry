#!/bin/sh
# Builds a statically linked Linux component:
#
#   podman run --rm -v "$PWD:/source" -w /source docker.io/library/alpine:3.22 \
#     sh scripts/build-component-alpine.sh COMPONENT_DIRECTORY
set -eu

apk add --no-cache bash curl gcc g++ make perl xz tar git binutils \
  gmp-dev gmp-static libffi-dev ncurses-dev ncurses-static zlib-dev zlib-static >/dev/null

export GHCUP_INSTALL_BASE_PREFIX=/root
export PATH=/root/.ghcup/bin:$PATH
curl -sSfL "https://downloads.haskell.org/ghcup/$(uname -m)-linux-ghcup" -o /usr/local/bin/ghcup
chmod +x /usr/local/bin/ghcup
ghcup install ghc "${GHC_VERSION:-9.14.1}" --set
ghcup install cabal "${CABAL_VERSION:-3.16.1.0}" --set

bash scripts/build-component.sh "$1"
