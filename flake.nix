# SPDX-FileCopyrightText: 2021 Serokell <https://serokell.io/>
#
# SPDX-License-Identifier: CC0-1.0

{
  description = "asapo-inspector";

  inputs = {
    nixpkgs.url = "nixpkgs/nixos-25.05";
    flake-utils.url = "github:numtide/flake-utils";
    desy-flake.url = "git+https://gitlab.desy.de/philipp.middendorf/desy-flake";
  };

  outputs = { self, nixpkgs, flake-utils, desy-flake }:
    flake-utils.lib.eachDefaultSystem
      (system:
        let
          pkgs = import nixpkgs {
            inherit system;
            overlays = [ desy-flake.overlays.default ];
          };

          haskellPackages = pkgs.haskellPackages.override
            {
              overrides = self: super: {
                hs-asapo = (
                  self.callHackageDirect
                    {
                      pkg = "hs-asapo";
                      ver = "0.10.0";
                      sha256 = "sha256-Fb6qLmSSFcvTnOTTe2qWCMV0gijbXO1C+2x3sHTWr6Y=";
                    }
                    {
                      libasapo-consumer = pkgs.asapo-libs-devel;
                      libasapo-producer = pkgs.asapo-libs-devel;
                    }).overrideAttrs (oldAttrs: {
                  buildInputs = oldAttrs.buildInputs ++ [ pkgs.pkg-config pkgs.asapo-libs-devel ];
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
