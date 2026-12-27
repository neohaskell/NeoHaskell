{
  pkgs,
  haskellPackages,
  workspace ? false,
}:
{
  packages ? [ "nhcore" ],
  package ? null,
}:
let
  inherit (pkgs) lib;
  application = haskellPackages.callPackage package { };
  # Executable-only Cabal derivations do not propagate their library inputs.
  # Follow ordinary intermediate libraries too, without pulling in test tools.
  runtimeInputs = drv:
    let
      deps = drv.getCabalDeps or { };
      inputs =
        if drv ? getCabalDeps then
          (deps.buildDepends or [ ]) ++ (deps.libraryHaskellDepends or [ ]) ++ (deps.executableHaskellDepends or [ ])
        else
          drv.propagatedBuildInputs or [ ];
    in
    builtins.filter lib.isDerivation inputs;
  frameworkDeps = drv: builtins.filter (dep: dep ? neoRuntimeDeps) (runtimeInputs drv);
  selectedPackages = map (
    name: haskellPackages.${name} or (throw "Unknown Haskell package '${name}'")
  ) packages ++ lib.optionals (package != null) (frameworkDeps application);
  node = drv: { key = drv.drvPath; inherit drv; };
  packageClosure = builtins.genericClosure {
    startSet = map node (selectedPackages ++ lib.optional (package != null) application);
    operator = item: map node (runtimeInputs item.drv);
  };
  neoRuntimeDeps = lib.unique (
    lib.concatMap (item: item.drv.neoRuntimeDeps or [ ]) packageClosure
  );
  ghc = haskellPackages.ghcWithPackages (_: lib.unique selectedPackages);
  shells = import ./shells.nix { inherit pkgs haskellPackages; };
in
{
  inherit ghc neoRuntimeDeps;
  devShells = shells.mkHaskellShells { inherit ghc neoRuntimeDeps workspace; };
}
// lib.optionalAttrs (package != null) {
  package =
    if neoRuntimeDeps == [ ] then
      application
    else
      application.overrideAttrs (old: {
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.makeWrapper ];
        postFixup = (old.postFixup or "") + ''
          for executable in "''${bin:-$out}"/bin/*; do
            if [[ -f "$executable" && -x "$executable" ]]; then
              wrapProgram "$executable" --prefix PATH : ${lib.escapeShellArg (lib.makeBinPath neoRuntimeDeps)}
            fi
          done
        '';
      });
}
