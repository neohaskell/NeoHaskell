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
  frameworkDeps = drv: builtins.filter (dep: dep ? neoRuntimeDeps) (drv.propagatedBuildInputs or [ ]);
  selectedPackages = map (
    name: haskellPackages.${name} or (throw "Unknown Haskell package '${name}'")
  ) packages ++ lib.optionals (package != null) (frameworkDeps application);
  node = drv: { key = drv.drvPath; inherit drv; };
  packageClosure = builtins.genericClosure {
    startSet = map node (selectedPackages ++ lib.optional (package != null) application);
    operator = item: map node (frameworkDeps item.drv);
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
  package = application;
}
