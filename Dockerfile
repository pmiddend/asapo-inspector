FROM alpine:3.22

# asapo dependencies
RUN apk add cmake make gcc build-base git curl-dev curl-static libpsl-static libidn2-static brotli-static nghttp2-static nghttp3-static openssl-libs-static zlib-static zstd-static libunistring-static pcre2-dev pcre2-static
# ghc dependencies
RUN apk add curl binutils-gold gcc g++ git gmp gmp-static gmp-dev libc-dev libffi-dev make musl-dev ncurses-dev perl pkgconfig tar xz
# Although we don't really build the Python libraries on Alpine,
# Python is still needed for tests and stuff.
RUN apk add python3
COPY docker-build/asapo /asapo
COPY docker-build/build-asapo-alpine.sh /asapo/build-asapo-alpine.sh
WORKDIR /asapo
RUN ./build-asapo-alpine.sh

# Install ghcup
RUN mkdir /test-project
COPY *.cabal /test-project
COPY app /test-project/app
COPY docker-build/install-ghcup.sh /test-project/
COPY docker-build/build-test-app.sh /test-project/
WORKDIR /test-project
RUN ./install-ghcup.sh
RUN ./build-test-app.sh

