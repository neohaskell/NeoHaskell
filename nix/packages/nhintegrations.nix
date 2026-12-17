{
  lib,
  mkDerivation,
  pkgs,
  src,
  version,
  base,
  directory,
  hspec,
  hspec-discover,
  http-types,
  nhcore,
  wai,
  warp,
}:
let
  libraryDependencies = [
    base
    directory
    nhcore
  ];
  runtimeTools = [
    (lib.getBin pkgs.ffmpeg-headless)
    pkgs.poppler-utils
  ];
in
mkDerivation {
  pname = "nhintegrations";
  inherit src version;
  libraryHaskellDepends = libraryDependencies;
  testHaskellDepends = libraryDependencies ++ [
    hspec
    http-types
    wai
    warp
  ];
  testToolDepends = [
    hspec-discover
    pkgs.python3
  ]
  ++ runtimeTools;

  doHaddock = false;
  doCheck = false;
  license = lib.licenses.asl20;
  passthru = {
    neoRuntimeDeps = runtimeTools;
  };
}
