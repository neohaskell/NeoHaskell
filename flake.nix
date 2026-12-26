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
        framework = pkgs.lib.getAttrs [
          "neoctl"
          "nh-auth"
          "nh-contracts"
          "nh-contracts-test-kit"
          "nh-event-store-postgres"
          "nh-file-upload"
          "nh-file-upload-postgres"
          "nh-file-upload-s3"
          "nh-file-upload-test-kit"
          "nh-file-upload-web"
          "nh-foundations"
          "nh-http"
          "nh-integration-acs"
          "nh-integration-audio-transcribe"
          "nh-integration-azure-ai"
          "nh-integration-brevo"
          "nh-integration-command-router"
          "nh-integration-ocr-ai"
          "nh-integration-openrouter"
          "nh-integration-oura"
          "nh-integration-pdf"
          "nh-integration-video"
          "nh-launcher"
          "nh-postgres"
          "nh-query-store-postgres"
          "nh-runtime"
          "nh-runtime-tests"
          "nh-schema"
          "nh-th"
          "nh-th-tests"
          "nh-transport-cli"
          "nh-transport-mcp"
          "nh-transport-web"
          "nhcore"
          "nhintegrations"
          "nhtestbed"
        ] haskellPackages;
        inherit (framework) neoctl;
        workspace = project true {
          # Cabal's workspace-only suites also need these test libraries offline.
          packages = builtins.filter (name: !(pkgs.lib.hasSuffix "-tests" name)) (builtins.attrNames framework)
            ++ [ "quickcheck-instances" "wai-extra" ];
        };
        rust = command: pkgs.callPackage ./nix/neo-package.nix {
          inherit command;
          cargoArtifactHooks = crane.mkLib pkgs;
        };
        neo = rust "neo";
        neo-installer = rust "neo-installer";
        counter-runtime = haskellPackages.callPackage ./testbed/scripts/event-model-runtime/package.nix { inherit pkgs; };
        fixturePackages = [
          "crypton-connection"
          "crypton-x509-store"
          "http-client"
          "http-client-tls"
          "http-types"
          "tls"
        ];
        fixtureFramework = (removeAttrs framework [
          "neoctl"
          "nh-runtime-tests"
          "nh-th-tests"
        ]) // { nhtestbed = haskellPackages.nhtestbed-fixture-library; };
        fixtureGhc = haskellPackages.ghcWithPackages (hpkgs:
          map (name: hpkgs.${name}) fixturePackages ++ builtins.attrValues fixtureFramework
        );
        framework-runtime = pkgs.mkShell {
          packages = with pkgs; [
            bind.host
            (lib.getBin curl)
            hurl
            lsof
            (lib.getBin postgresql)
            python3
          ];
        };
        framework-fixtures = pkgs.mkShell {
          packages = [
            fixtureGhc
            haskellPackages.doctest
            pkgs.openssl
            (pkgs.python3.withPackages (ps: [ ps.pyyaml ]))
          ];
          NH_FIXTURE_GHC = "${fixtureGhc}/bin";
        };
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
        legacyPackages = pkgs // {
          ciOwned = framework // {
            inherit neo neo-pair neo-toolchain;
            "neo.rustDeps" = neo.rustDeps;
            "neo-toolchain.ghc" = (project false { }).ghc;
          };
          ciFramework = {
            packages = framework;
            checks = self.checks.${system};
            live = { inherit (haskellPackages) nhcore-live-tests; };
          };
        };
        packages = framework // {
          inherit counter-runtime neo neo-installer neo-toolchain neo-pair;
          inherit (haskellPackages) nhcore-live-tests;
        };
        # Test-only dependencies must not enter the libraries' Darwin link directories.
        checks = framework // pkgs.lib.mapAttrs (_: drv: drv.override { doCheck = true; })
          (pkgs.lib.getAttrs [
            "nh-auth"
            "nh-contracts"
            "nh-contracts-test-kit"
            "nh-file-upload"
            "nh-file-upload-postgres"
            "nh-file-upload-s3"
            "nh-file-upload-test-kit"
            "nh-file-upload-web"
            "nh-foundations"
            "nh-http"
            "nh-integration-acs"
            "nh-integration-audio-transcribe"
            "nh-integration-azure-ai"
            "nh-integration-brevo"
            "nh-integration-command-router"
            "nh-integration-ocr-ai"
            "nh-integration-openrouter"
            "nh-integration-oura"
            "nh-launcher"
            "nh-postgres"
            "nh-query-store-postgres"
            "nh-runtime"
            "nh-schema"
            "nh-transport-cli"
            "nh-transport-mcp"
            "nh-transport-web"
            "nhintegrations"
          ] framework) // {
            inherit (haskellPackages) nhcore-tests;
            nh-event-store-postgres = framework.nh-event-store-postgres.override {
              doCheck = true;
              preCheck = "export HSPEC_OPTIONS=--fail-on=empty POSTGRES_AVAILABLE=true";
            };
          };
        apps = pkgs.lib.mapAttrs (name: package: {
          type = "app";
          program = "${package}/bin/${name}";
        }) { inherit neo neoctl neo-installer; };
        devShells = workspace.devShells // {
          inherit framework-runtime framework-fixtures;
          inherit (import ./nix/shells.nix { inherit pkgs haskellPackages; }) neo;
        };
      });
}
