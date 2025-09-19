# SPDX-FileCopyrightText: 2021 Serokell <https://serokell.io/>
#
# SPDX-License-Identifier: CC0-1.0

{
  description = "asapo-inspector";

  inputs = {
    nixpkgs.url = "nixpkgs/nixos-25.05";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem
      (system:
        let
          build-asapo-core = final: with final; stdenv.mkDerivation rec {
            pname = "asapo";

            version = "25.03.0";

            src = fetchurl {
              url = "https://gitlab.desy.de/asapo/asapo/-/archive/${version}/asapo-${version}.tar.gz";
              hash = "sha256-DzqjHU4iqunrPTNV22D7FHZTBNzTh1A75qxfc2/VHBE=";
            };

            nativeBuildInputs = [ cmake ];

            buildInputs = [
              curl
              rdkafka
              mongoc
              cyrus_sasl
              # Python is not strictly needed, but the build wants it present.
              python3
            ];

            cmakeFlags = [
              "-DBUILD_PYTHON=OFF"
              # This is actually just to let cmake not build the clients. We
              # build them ourselves, with Nix methods.
              "-DBUILD_CLIENTS_ONLY=ON"
            ];

            # Currently, asapo needs git to evaluate the current branch, which
            # doesn't work when you have a tar file as the source.
            patches = [ ./remove-git.patch ];

            # The bundled rapidjson doesn't compile with gcc-14 and higher.
            postPatch = ''
              rm -r 3d_party/rapidjson/include/rapidjson
              cp -R ${rapidjson}/include 3d_party/rapidjson
            '';

          };

          asapo-overlay = final: prev: {
            asapo-core = build-asapo-core prev;
            libasapo-consumer = build-asapo-core prev;
            libasapo-producer = build-asapo-core prev;
          };

          pkgs = import nixpkgs {
            inherit system;
            overlays = [ asapo-overlay ];
          };

          haskellPackages = pkgs.haskellPackages.override
            {
              overrides = self: super: {
                hs-asapo = (self.callHackageDirect
                  {
                    pkg = "hs-asapo";
                    ver = "0.9.2";
                    sha256 = "sha256-o/HSjn1GNjINgY6nNh7qaVAV9urkHdOfVqDag1MumX0=";
                  }
                  {
                    libasapo-consumer = pkgs.asapo-core;
                    libasapo-producer = pkgs.asapo-core;
                  }).overrideAttrs (oldAttrs: {
                  buildInputs = oldAttrs.buildInputs ++ [ pkgs.pkg-config pkgs.asapo-core ];
                });
              };
            };

          packageName = "asapo-inspector";

        in
        {
          packages.${packageName} =
            haskellPackages.callCabal2nix packageName self { };

          packages.default = self.packages.${system}.${packageName};

          defaultPackage = self.packages.${system}.default;

          devShells.default =
            pkgs.mkShell {
              buildInputs = with pkgs; [
                haskellPackages.haskell-language-server
                cabal-install
                haskellPackages.hlint
                haskellPackages.apply-refact
                # pkgs.libasapo-consumer
                pkg-config
              ];
              inputsFrom = [ self.packages.${system}.asapo-inspector.env ];

              # From https://github.com/ulidtko/cabal-doctest
              # These environment variables are important. Without these,
              # doctest doesn't pick up nix's version of ghc, and will fail
              # claiming it can't find your dependencies
              # shellHook =
              #   let
              #     myHaskell = (pkgs.haskellPackages.ghcWithHoogle (p: with p; [
              #       clock
              #       timerep
              #       text
              #       time
              #       bytestring
              #       doctest
              #     ]));
              #   in
              #   ''
              #     export NIX_GHC=${myHaskell}/bin/ghc
              #     export NIX_GHC_LIBDIR=${myHaskell}/lib/ghc-${haskellPackages.ghc.version}/lib
              #   '';
            };
          devShell = self.devShells.${system}.default;
        });
}
