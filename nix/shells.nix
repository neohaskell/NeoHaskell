{ pkgs, haskellPackages }:
let
  inherit (pkgs) lib;
in
rec {
  mkHaskellShells =
    {
      ghc,
      neoRuntimeDeps,
      workspace ? false,
      hurl ? pkgs.hurl,
    }:
    let
      ci = pkgs.mkShell {
        name = "neo-ci";
        packages = [
          ghc
          pkgs.cabal-install
          haskellPackages.hspec-discover
          hurl
        ]
        ++ lib.optional pkgs.stdenv.hostPlatform.isLinux pkgs.mold
        ++ map lib.getBin neoRuntimeDeps;
        shellHook = ''
          export NIX_GHC="${ghc}/bin/ghc"
          export NIX_GHCPKG="${ghc}/bin/ghc-pkg"
          export NIX_GHC_LIBDIR=$("$NIX_GHC" --print-libdir)
        '';
      };
      dev = pkgs.mkShell {
        name = "neo-dev";
        inputsFrom = [ ci ];
        packages =
          with haskellPackages;
          [
            haskell-language-server
            hlint
            fourmolu
            hoogle
            doctest
          ]
          ++ lib.optionals workspace [
            cabal-gild
            ghcid
            hiedb
            markdown-unlit
            (pkgs.callPackage ./act.nix { })
            pkgs.git
            pkgs.nixfmt
            (pkgs.python3.withPackages (ps: [ ps.pyyaml ]))
          ];
        shellHook = lib.optionalString workspace ''
          _nh_root="''${NEOHASKELL_ROOT:-$(git rev-parse --show-toplevel 2>/dev/null || pwd)}"
          export NEOHASKELL_ROOT="$_nh_root"
          export NEOHASKELL_SHELL_FP=$("$_nh_root/.agents/skills/neohaskell-best-practices/scripts/toolchain-fp" 2>/dev/null || true)
          if [ -z "$NEOHASKELL_SHELL_FP" ]; then
            echo "with-toolchain: toolchain fingerprint unavailable; fast path disabled" >&2
          fi
          export NEOHASKELL_SHELL_PATH="$PATH"
          unset _nh_root
        '';
      };
    in
    {
      inherit ci dev;
      default = dev;
    };

  consumer =
    let
      external = dep: !(dep ? neoRuntimeDeps);
      ghc = haskellPackages.ghcWithPackages (
        ps: lib.filter external (ps.nhcore.propagatedBuildInputs ++ ps.nhintegrations.propagatedBuildInputs)
      );
      starter = lib.importJSON ../neo/starter/flake.lock;
      nodes = starter.nodes;
      haskellNix = nodes.${nodes.${starter.root}.inputs.haskellNix};
      starterPkgs = import (builtins.fetchTree nodes.${haskellNix.inputs.nixpkgs-unstable}.locked) {
        inherit (pkgs.stdenv.hostPlatform) system;
      };
      shells = mkHaskellShells {
        inherit (starterPkgs) hurl;
        inherit ghc;
        neoRuntimeDeps = [ ];
      };
    in
    shells.ci.overrideAttrs (old: {
      nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.pkg-config ];
      buildInputs = old.buildInputs ++ [
        pkgs.libpq
        pkgs.zlib
      ];
    });

  neo = pkgs.mkShell {
    name = "neo-rust";
    packages = with pkgs; [
      cargo
      rustc
      rustfmt
      clippy
      git
      python3
      nodejs_22
      pnpm
    ];
  };
}
