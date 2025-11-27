#!/bin/sh

set -eu

# asapo dependencies
apk add cmake make gcc build-base git curl-dev curl-static libpsl-static libidn2-static brotli-static nghttp2-static nghttp3-static openssl-libs-static zlib-static zstd-static libunistring-static pcre2-dev pcre2-static
# ghc dependencies
apk add curl binutils-gold gcc g++ git gmp gmp-static gmp-dev libc-dev libffi-dev make musl-dev ncurses-dev perl pkgconfig tar xz
# specific haskell dependencies
apk add ncurses-static
# Although we don't really build the Python libraries on Alpine,
# Python is still needed for tests and stuff.
apk add python3

git clone -b branch-with-all-alpine-fixes https://gitlab.desy.de/asapo/asapo.git

cp docker-build/build-asapo-alpine.sh asapo/
cd asapo

curl --location --output user-ptr.patch https://gitlab.desy.de/asapo/asapo/commit/1f714c27eb12b32a330d28f9f09022641084a638.diff
git apply user-ptr.patch

./build-asapo-alpine.sh

cd ..

./docker-build/install-ghcup.sh
./docker-build/build-test-app.sh

