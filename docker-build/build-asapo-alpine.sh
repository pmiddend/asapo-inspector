#!/bin/sh

set -eu

[ -d build ] && exit 1

# find_package only finds the static .a version of curl if we
# explicitly remove the .so file here
rm /usr/lib/libcurl.so

mkdir build
cd build
cmake \
    -DBUILD_CLIENTS_ONLY=ON\
    -DBUILD_PYTHON=OFF\
    -DBUILD_SHARED_CLIENT_LIBS=OFF\
    -DCURL_USE_LIBPSL=OFF\
    -DCURL_USE_STATIC_LIBS=TRUE\
    ..

make -j$(nproc) VERBOSE=1 install
