{
  pkgs,
  mkDerivation,
  base,
  nh-contracts,
  nhcore,
  nh-event-store-postgres,
  nh-foundations,
  nh-launcher,
  nh-runtime,
  nh-th,
  nh-transport-cli,
  nh-transport-web,
}:
mkDerivation {
  pname = "counter-runtime";
  version = "0.1.0.0";
  src = pkgs.lib.fileset.toSource {
    root = ../../..;
    fileset = pkgs.lib.fileset.unions [
      ./counter-runtime.cabal
      ./Main.hs
      ../../../neo/starter/src
    ];
  };
  sourceRoot = "source/testbed/scripts/event-model-runtime";
  isLibrary = false;
  isExecutable = true;
  enableSharedLibraries = false;
  doHaddock = false;
  executableHaskellDepends = [
    base
    nh-contracts
    nhcore
    nh-event-store-postgres
    nh-foundations
    nh-launcher
    nh-runtime
    nh-th
    nh-transport-cli
    nh-transport-web
  ];
  license = pkgs.lib.licenses.asl20;
  mainProgram = "counter-runtime";
}
