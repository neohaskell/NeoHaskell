{ pkgs }:
let
  inherit (pkgs) lib;
  cabalVersion =
    cabalFile:
    let
      matches = map (builtins.match "version:[ \t]*([0-9]+(\\.[0-9]+)*)[ \t]*") (
        lib.splitString "\n" (builtins.readFile cabalFile)
      );
      version = lib.findFirst (
        match: match != null
      ) (throw "Missing version in ${toString cabalFile}") matches;
    in
    builtins.head version;
  packageSource =
    root: paths:
    lib.fileset.toSource {
      inherit root;
      fileset = lib.fileset.unions paths;
    };
in
assert pkgs.haskellPackages.ghc.version == "9.10.3";
pkgs.haskellPackages.extend (
  final: _prev: {
    nhcore = final.callPackage ./packages/nhcore.nix {
      version = cabalVersion ../core/nhcore.cabal;
      src = packageSource ../core [
        ../core/LICENSE
        ../core/nhcore.cabal
        ../core/auth
        ../core/concurrency
        ../core/config
        ../core/core
        ../core/decimal
        ../core/http
        ../core/json
        ../core/launcher
        ../core/layout
        ../core/meta
        ../core/neoql
        ../core/options-parser
        ../core/parser
        ../core/schema
        ../core/service
        ../core/system
        ../core/test
        ../core/test-auth
        ../core/test-auth-dns
        ../core/test-core
        ../core/test-integration
        ../core/test-service
        ../core/test-worker-queue
        ../core/testlib
        ../core/traits
      ];
    };

    nhintegrations = final.callPackage ./packages/nhintegrations.nix {
      version = cabalVersion ../integrations/nhintegrations.cabal;
      inherit pkgs;
      src = packageSource ../integrations [
        ../integrations/LICENSE
        ../integrations/nhintegrations.cabal
        ../integrations/Integration
        ../integrations/test
      ];
    };

    nhtestbed = final.callPackage ./packages/nhtestbed.nix {
      version = cabalVersion ../testbed/nhtestbed.cabal;
      inherit pkgs;
      src = packageSource ../testbed [
        ../testbed/LICENSE
        ../testbed/nhtestbed.cabal
        ../testbed/launcher
        ../testbed/spec-demo
        ../testbed/src
        ../testbed/test-datetime-schema
        ../testbed/test-erasure
      ];
    };

    neoctl = final.callPackage ./packages/neoctl.nix {
      version = cabalVersion ../neoctl/neoctl.cabal;
      src = packageSource ../neoctl [
        ../neoctl/neoctl.cabal
        ../neoctl/launcher
        ../neoctl/src
        ../neoctl/tests
      ];
    };
  }
)
