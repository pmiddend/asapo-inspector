#!/bin/sh

set -eu

. ~/.ghcup/env

cabal build --enable-executable-static -fuse-static

# mkdir test-app
# cd test-app
# cabal init --non-interactive
# cabal install --lib hs-asapo
# cabal build --enable-executable-static
# mkdir out/
# cp "$(cabal -v0 list-bin exe:test-app)" out/
