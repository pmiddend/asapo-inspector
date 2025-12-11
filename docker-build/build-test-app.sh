#!/bin/sh

set -eu

. ~/.ghcup/env

cabal build --enable-executable-static -fuse-static
cp dist-newstyle/build/x86_64-linux/ghc-9.10.3/asapo-inspector-0.1.0.0/x/asapo-inspector/build/asapo-inspector/asapo-inspector asapo-inspector
strip asapo-inspector
# mkdir test-app
# cd test-app
# cabal init --non-interactive
# cabal install --lib hs-asapo
# cabal build --enable-executable-static
# mkdir out/
# cp "$(cabal -v0 list-bin exe:test-app)" out/
