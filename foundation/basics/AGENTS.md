# Basics

This package owns basic types, operators, and syntax shared across NeoHaskell. Start with `src/Basics.hs`. Keep dependencies limited to the language libraries these modules import.

From the repository root, build the Cabal target with `nix develop --command cabal build lib:nhbasics` or build the standalone Nix package with `nix build .#nhbasics`.
