{
  description = "NeoHaskell framework, tools and development shells";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    crane.url = "github:ipetkov/crane/544d09fecc8c2338542c57f3f742f1a0c8c71e13";
  };

  nixConfig = {
    extra-substituters = [ "https://cache.nixos.org" "https://neohaskell.cachix.org" ];
    extra-trusted-public-keys = [
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "neohaskell.cachix.org-1:mo2cLaGbwqbrxs9xhqKK8jeNsn3osi7t6XoAmxSZssc="
    ];
  };

  outputs = { self, nixpkgs, flake-utils, crane }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
      forSystem = system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          haskellPackages = import ./nix/haskell-packages.nix { inherit pkgs; };
        in {
          inherit pkgs haskellPackages;
          project = workspace: import ./nix/mk-neo-project.nix {
            inherit pkgs haskellPackages workspace;
          };
        };
    in {
      lib.mkNeoProject = { system, ... }@args:
        (forSystem system).project false (removeAttrs args [ "system" ]);
    } // flake-utils.lib.eachSystem systems (system:
      let
        inherit (forSystem system) pkgs haskellPackages project;
        inherit (haskellPackages) nhcore nhintegrations nhtestbed neoctl;
        shells = import ./nix/shells.nix { inherit pkgs haskellPackages; };
        workspace = project true {
          packages = [ "nhcore" "nhintegrations" "nhtestbed" "neoctl" ];
        };
        rust = command: pkgs.callPackage ./nix/neo-package.nix {
          inherit command;
          cargoArtifactHooks = crane.mkLib pkgs;
        };
        neo = rust "neo";
        neo-installer = rust "neo-installer";
        neo-toolchain = pkgs.symlinkJoin {
          name = "neo-toolchain";
          paths = [ (project false { }).ghc haskellPackages.cabal-install ];
        };
        neo-pair = pkgs.runCommand "neo-pair-${neo.version}" { } ''
          mkdir -p "$out/bin" "$out/share/neohaskell"
          ln -s ${neo}/bin/neo "$out/bin/neo"
          ln -s ${neoctl}/bin/neoctl "$out/bin/neoctl"
          ln -s ${neo-toolchain} "$out/share/neohaskell/toolchain"
          test -x "$out/bin/neo"
          test -x "$out/bin/neoctl"
        '';
      in {
        legacyPackages = pkgs;
        packages = { inherit nhcore nhintegrations nhtestbed neo neoctl neo-installer neo-toolchain neo-pair; };
        apps = pkgs.lib.mapAttrs (name: package: {
          type = "app";
          program = "${package}/bin/${name}";
        }) { inherit neo neoctl neo-installer; };
        devShells = workspace.devShells // pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
          inherit (shells) consumer;
        } // {
          inherit (shells) neo;
        };
      });
}
