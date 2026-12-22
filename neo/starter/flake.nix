{
  description = "NeoHaskell project";

  inputs.haskellNix.url = "github:input-output-hk/haskell.nix";
  inputs.nixpkgs.follows = "haskellNix/nixpkgs-unstable";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  inputs.neohaskell.url = "git+https://github.com/neohaskell/neohaskell.git?rev=d732b49f8e11b91fe5421cc9a3840cba4ed2e7db";
  inputs.neohaskell.flake = false;

  outputs = { self, nixpkgs, flake-utils, haskellNix, neohaskell }:
    let
      supportedSystems =
        [ "x86_64-linux" "x86_64-darwin" "aarch64-linux" "aarch64-darwin" ];

      config = if builtins.pathExists ./neo.json then builtins.fromJSON (builtins.readFile ./neo.json) else {};
      modern = builtins.pathExists (neohaskell + "/nix/mk-neo-project.nix");
      neohaskellCommit = "d732b49f8e11b91fe5421cc9a3840cba4ed2e7db";

    in flake-utils.lib.eachSystem supportedSystems (system:
      let
        overlays = [
          haskellNix.overlay
          (final: _prev: {
            hixProject = final.haskell-nix.hix.project ({
              src = ./.;

              inputMap = {
                "https://github.com/neohaskell/neohaskell.git/${neohaskellCommit}" = neohaskell.frameworkPackageSource or neohaskell;
              };
              shell.tools.hspec-discover = final.lib.mkDefault "latest";
              shell.buildInputs = with final; [
                bashInteractive
                hurl
                postgresql
                libpq
                zlib
                pkg-config
              ];
            } // final.lib.optionalAttrs modern {
              # Hix defaults to ghc96 at priority 1000. A project can still set its own compiler.
              compiler-nix-name = final.lib.mkOverride 900 "ghc9103";
            });
          })
        ];
        pkgs = import nixpkgs {
          inherit system overlays;
          inherit (haskellNix) config;
        };
        project = pkgs.hixProject;
        toolchainFile = neohaskell + "/neo/starter/nix/toolchain.nix";
        toolchain = import toolchainFile {
          inherit pkgs;
          frameworkSource = neohaskell;
          frameworkRevision = neohaskellCommit;
        };
        starterLock = builtins.fromJSON
          (builtins.readFile (neohaskell + "/neo/starter/flake.lock"));
        starterInputs = starterLock.nodes.${starterLock.root}.inputs;
        starterHaskellNix = starterLock.nodes.${starterInputs.haskellNix};
        starterNixpkgs = starterLock.nodes.${starterHaskellNix.inputs.nixpkgs-unstable};
        usesSharedTools =
          system != "x86_64-darwin"
          && builtins.pathExists toolchainFile
          && (haskellNix.rev or null) == starterHaskellNix.locked.rev
          && (nixpkgs.rev or null) == starterNixpkgs.locked.rev
          && project.args.compiler-nix-name == toolchain.compiler
          && (project.args.ghcOverride or null) == null
          && (project.args.ghc or null) == null
          && pkgs.lib.all (tool: (project.args.shell.tools.${tool} or null)
            == toolchain.toolVersions.${tool}) (builtins.attrNames toolchain.toolVersions);
        projectWithSigning =
          if system == "aarch64-darwin" && builtins.pathExists toolchainFile
          then project.appendModule { modules = toolchain.packageModules or [ ]; }
          else project;
        shellProject = if usesSharedTools then projectWithSigning.appendModule {
          shell.withHoogle = pkgs.lib.mkDefault false;
          shell.tools = pkgs.lib.mkForce (builtins.removeAttrs project.args.shell.tools
            (builtins.attrNames toolchain.toolVersions));
          shell.nativeBuildInputs = builtins.attrValues toolchain.tools
            ++ [ toolchain.editorTools toolchain.hoogle ];
        } else projectWithSigning;
        flake = shellProject.flake { };
        native = let
          src = ./.;
          inherit (config) name;
          # The release manifest pins a source input. Open that immutable tree as a
          # flake so the consumer also uses the framework's own locked Nixpkgs.
          framework = builtins.getFlake (builtins.unsafeDiscardStringContext
            "path:${neohaskell.outPath}?narHash=${neohaskell.narHash}");
          pkgs = framework.legacyPackages.${system};
          project = framework.lib.mkNeoProject {
            inherit system;
            packages = [
              "nhcore" "nh-foundations" "nh-contracts" "nh-schema" "nh-th" "nh-runtime"
              "nh-transport-web" "nhintegrations" "nh-launcher" "nh-contracts-test-kit"
              "hspec" "QuickCheck" "quickcheck-instances" "aeson" "uuid"
            ];
          };
          toolchain = framework.packages.${system}.neo-toolchain;
          application = framework.lib.mkNeoProject {
            inherit system;
            package = { callCabal2nix, hspec-discover }:
              pkgs.haskell.lib.compose.addTestToolDepend hspec-discover (callCabal2nix name src { });
          };
        in {
          legacyPackages = pkgs;
          neoShellNixpkgs = framework.inputs.nixpkgs.outPath;
          neoToolchains = {
            storePath = toolchain.outPath;
            frameworkRevision = neohaskellCommit;
          };
          devShells = project.devShells // {
            default = pkgs.mkShell {
              NEO_CABAL_PROJECT = "cabal.project.neo";
              inputsFrom = [ project.devShells.ci ];
              packages = with pkgs; [ bashInteractive postgresql libpq zlib pkg-config ];
            };
          };
          inherit (flake) ciJobs hydraJobs;
          checks = {
            "${name}:test:${name}-test" = flake.checks."${name}:test:${name}-test";
            default = application.package;
          };
          apps = {
            "${name}:test:${name}-test" = flake.apps."${name}:test:${name}-test";
          } // pkgs.lib.optionalAttrs ((config.type or "executable") != "library") {
            "${name}:exe:${name}" = flake.apps."${name}:exe:${name}";
            default = { type = "app"; program = "${application.package}/bin/${name}"; };
          };
          packages = {
            "${name}:lib:${name}" = flake.packages."${name}:lib:${name}";
            "${name}:test:${name}-test" = flake.packages."${name}:test:${name}-test";
            default = application.package;
            neo-toolchain = toolchain;
            neo-project-plan = pkgs.haskellPackages.haskellSrc2nix {
              inherit name;
              src = src + "/${name}.cabal";
            };
          } // pkgs.lib.optionalAttrs ((config.type or "executable") != "library") {
            "${name}:exe:${name}" = flake.packages."${name}:exe:${name}";
          };
        };
      in if !(config ? name) then { legacyPackages = pkgs; }
      else if modern && system != "x86_64-darwin" && !builtins.pathExists ./nix/hix.nix
        && builtins.removeAttrs (config.dependencies or {}) [ "neo" ] == {} then native
      else flake // {
        legacyPackages = pkgs;
        neoShellNixpkgs = nixpkgs.outPath;
        neoToolchains = if usesSharedTools then {
          storePath = toolchain.bundle.outPath;
          frameworkRevision = neohaskellCommit;
        } else null;
        packages = flake.packages // {
          neo-project-plan = shellProject.plan-nix;
        } // pkgs.lib.optionalAttrs usesSharedTools {
          neo-toolchain = toolchain.bundle;
        };
      });

  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://neohaskell.cachix.org"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "neohaskell.cachix.org-1:mo2cLaGbwqbrxs9xhqKK8jeNsn3osi7t6XoAmxSZssc="
    ];
    allow-import-from-derivation = "true";
  };
}
