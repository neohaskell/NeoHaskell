{
  lib,
  mkDerivation,
  pkgs,
  src,
  version,
  QuickCheck,
  base,
  hspec,
  nhcore,
  nhintegrations,
}:
let
  frameworkDependencies = [
    nhcore
    nhintegrations
  ];
in
mkDerivation {
  pname = "nhtestbed";
  inherit src version;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = frameworkDependencies;
  executableHaskellDepends = frameworkDependencies;
  testHaskellDepends = frameworkDependencies ++ [
    QuickCheck
    base
    hspec
  ];

  doHaddock = false;
  license = lib.licenses.asl20;
  passthru = {
    neoRuntimeDeps = [
      (lib.getBin pkgs.curl)
      pkgs.postgresql
      pkgs.python3
    ];
  };
}
