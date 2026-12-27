{
  description = "NeoHaskell project";

  inputs.flake-utils.url = "github:numtide/flake-utils";
  inputs.neohaskell.url = "git+https://github.com/neohaskell/neohaskell.git?rev=53849361b53bf819ffe910164b311cc7f9fb4989";
  inputs.neohaskell.flake = false;

  outputs = { flake-utils, neohaskell, ... }:
    let
      neohaskellCommit = "53849361b53bf819ffe910164b311cc7f9fb4989";
      supportedSystems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
      # Evaluate the immutable source with the framework's own locked Nixpkgs.
      framework = builtins.getFlake (builtins.unsafeDiscardStringContext
        "path:${neohaskell.outPath}?narHash=${neohaskell.narHash}");
      # BEGIN NEO PROJECT
      name = "starter";
      isLibrary = false;
      externalSources = false;
      shellPackages = [
        "QuickCheck"
        "aeson"
        "base"
        "bytestring"
        "hspec"
        "nh-contracts"
        "nh-contracts-test-kit"
        "nh-foundations"
        "nh-launcher"
        "nh-runtime"
        "nh-schema"
        "nh-th"
        "nh-transport-web"
        "nhcore"
        "nhintegrations"
        "quickcheck-instances"
        "text"
        "uuid"
      ];
      # END NEO PROJECT
    in flake-utils.lib.eachSystem supportedSystems (system:
      let
        pkgs = framework.legacyPackages.${system};
        mkProject = framework.lib.mkNeoProject or
          (throw "Set neo-version in neo.json to a framework revision with mkNeoProject and split packages.");
        project = mkProject {
          inherit system;
          # Nixpkgs marks libraries bundled with GHC as null.
          packages = builtins.filter (name: (pkgs.haskellPackages.${name} or false) != null) shellPackages;
        };
        consumerShell = shell: shell.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.pkg-config ];
          # libpq.pc also needs the pkg-config files from its private dependencies.
          buildInputs = old.buildInputs ++ [ pkgs.libpq pkgs.zlib pkgs.openssl pkgs.curl ];
          shellHook = old.shellHook + ''
            export PATH="${project.ghc}/bin:$PATH"
          '';
        });
        toolchain = framework.packages.${system}.neo-toolchain;
        hasApplication = builtins.pathExists (./. + "/${name}.cabal");
        # callCabal2nix cannot resolve source overrides from cabal.project.
        application = if externalSources then
          throw "Use neo build or neo test to honor Git and file dependencies in cabal.project."
        else mkProject {
          inherit system;
          package = { callCabal2nix, hspec-discover }:
            pkgs.haskell.lib.compose.addTestToolDepend hspec-discover (callCabal2nix name ./. { });
        };
      in {
        devShells = rec {
          ci = consumerShell project.devShells.ci;
          dev = consumerShell project.devShells.dev;
          default = dev;
        };
        legacyPackages = pkgs;
        neoToolchains = {
          storePath = toolchain.outPath;
          frameworkRevision = neohaskell.rev or neohaskellCommit;
        };
        packages = { neo-toolchain = toolchain; } // pkgs.lib.optionalAttrs hasApplication {
          default = application.package;
        };
      } // pkgs.lib.optionalAttrs hasApplication {
        checks.default = application.package;
      } // pkgs.lib.optionalAttrs (hasApplication && !isLibrary) {
        apps.default = { type = "app"; program = "${application.package}/bin/${name}"; };
      });

  nixConfig = {
    extra-substituters = [ "https://cache.nixos.org" "https://neohaskell.cachix.org" ];
    extra-trusted-public-keys = [
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "neohaskell.cachix.org-1:mo2cLaGbwqbrxs9xhqKK8jeNsn3osi7t6XoAmxSZssc="
    ];
  };
}
