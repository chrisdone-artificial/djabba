{
  description = "djabba: a cell/blob store driven by hermetic inferior Claude agents";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    claude-code.url = "github:sadjow/claude-code-nix";
  };

  outputs = { self, nixpkgs, flake-utils, claude-code }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfree = true;
        };
        hpkgs = pkgs.haskellPackages;
        claude = claude-code.packages.${system}.default;
        djabba-unwrapped = pkgs.haskell.lib.justStaticExecutables
          (hpkgs.callCabal2nix "djabba" (pkgs.lib.cleanSource ./.) { });
        # Inferior agents run `claude`, and realized code is compiled with
        # `ghc` and `tsc`; fall back to pinned ones if the user's PATH has none.
        djabba = pkgs.symlinkJoin {
          name = "djabba";
          paths = [ djabba-unwrapped ];
          nativeBuildInputs = [ pkgs.makeWrapper ];
          postBuild = ''
            wrapProgram $out/bin/djabba --suffix PATH : ${pkgs.lib.makeBinPath [ claude hpkgs.ghc pkgs.typescript pkgs.esbuild ]}
          '';
        };
      in {
        packages.default = djabba;
        packages.djabba = djabba;
        packages.claude = claude;

        apps.default = flake-utils.lib.mkApp { drv = djabba; };

        devShells.default = hpkgs.shellFor {
          packages = _: [ (hpkgs.callCabal2nix "djabba" (pkgs.lib.cleanSource ./.) { }) ];
          withHoogle = false;
          # Packages for Haskell cells to import (see --ghc-package), beyond
          # what djabba itself depends on. examples/graph uses these.
          extraDependencies = p: { libraryHaskellDepends = [ p.warp p.wai p.http-types ]; };
          nativeBuildInputs = [
            pkgs.cabal-install
            hpkgs.haskell-language-server
            hpkgs.ormolu
            pkgs.sqlite
            pkgs.typescript
            pkgs.esbuild
            pkgs.nodejs
            claude
          ];
        };
      });
}
