{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hp = pkgs.haskellPackages.override {
          overrides = hself: hsuper: {
            app = hself.callCabal2nix "app" ./. { };
          };
        };
      in {
        packages.default = hp.app;
        devShells.default = hp.shellFor {
          packages = p: [ p.app ];
          nativeBuildInputs = [
            hp.cabal-install
            hp.haskell-language-server
            hp.fourmolu
            hp.hlint
          ];
        };
      });
}
