{
  description = "Flake to build the haskell-src package 'brick-panes'";

  nixConfig.bash-prompt-suffix = "brick-panes.env} ";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    levers = {
      url = "github:kquick/nix-levers";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    brick-src = {
      url = "github:jtdaugherty/brick";
      flake = false;
    };
    microlens-src = {
      url = "github:stevenfontanella/microlens";
      flake = false;
    };
    text-zipper-src = {
      url = "github:jtdaugherty/text-zipper";
      flake = false;
    };
    vty-src = {
      url = "github:jtdaugherty/vty";
      flake = false;
    };
    vty-crossplatform-src = {
      url = "github:jtdaugherty/vty-crossplatform";
      flake = false;
    };
    vty-unix-src = {
      url = "github:jtdaugherty/vty-unix";
      flake = false;
    };
  };

  outputs = { self, levers, nixpkgs
            , brick-src
            , microlens-src
            , text-zipper-src
            , vty-src
            , vty-crossplatform-src
            , vty-unix-src
            }:
    rec {

      apps = levers.eachSystem (s:
        rec
          {
            depmgr = levers.apps.${s}.depmgr;
          });

      devShells = levers.haskellShells
        { inherit nixpkgs;
          flake = self;
          defaultPkg = "brick-panes";
          ghcvers = s: ["ghc912"];
          # additionalPackages = pkgs.haskell.packages.ghc8107.profiteur
        };

      packages = levers.eachSystem (system:
        let
          pkgs = import nixpkgs { inherit system; };
          mkHaskell = levers.mkHaskellPkg { inherit nixpkgs system;
                                            nix-deriv-srcs = "${self}/nix";
                                          };
        in rec {
          default = brick-panes;
          brick-panes = mkHaskell "brick-panes" self {
            inherit brick vty;
          };
          brick =
            let cabaldata = builtins.readFile "${brick-src}/brick.cabal";
                cabalvm = builtins.match ".*\nversion:[ \t]+([^\n]+)\n.*" cabaldata;
                cabalversion = if builtins.isList cabalvm && builtins.length cabalvm > 0
                               then builtins.head cabalvm
                               else "0";
                args = if builtins.compareVersions "3.0" cabalversion == 1
                       then {
                         # not yet 3.0
                         inherit text-zipper vty vty-crossplatform;
                       }
                       else {
                         # brick 3.0 (note: requires text 2.1.2, which
                         # implies GHC 9.10 or later).
                         inherit text-zipper vty vty-crossplatform
                           microlens microlens-mtl microlens-platform microlens-th;
                       };
            in mkHaskell "brick" brick-src args;
          microlens = mkHaskell "microlens" "${microlens-src}/microlens" {};
          microlens-ghc = mkHaskell "microlens-ghc" "${microlens-src}/microlens-ghc" {
            inherit microlens;
          };
          microlens-mtl = mkHaskell "microlens-mtl" "${microlens-src}/microlens-mtl" {
            inherit microlens;
          };
          microlens-platform = mkHaskell "microlens-platform" "${microlens-src}/microlens-platform" {
            inherit microlens microlens-ghc microlens-mtl microlens-th;
          };
          microlens-th = mkHaskell "microlens-th" "${microlens-src}/microlens-th" {
            inherit microlens;
          };
          text-zipper = mkHaskell "text-zipper" text-zipper-src {};
          vty = mkHaskell "vty" vty-src {
            inherit microlens microlens-mtl;
          };
          vty-crossplatform = mkHaskell "vty-crossplatform"
            vty-crossplatform-src {
              inherit vty vty-unix;
            };
          vty-unix = mkHaskell "vty-unix" vty-unix-src {
            inherit microlens microlens-mtl microlens-th vty;
          };
        });
    };
}
