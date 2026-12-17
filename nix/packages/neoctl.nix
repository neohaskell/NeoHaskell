{
  lib,
  mkDerivation,
  src,
  stdenv,
  version,
  QuickCheck,
  aeson,
  base,
  bytestring,
  hspec,
  hspec-discover,
  nhcore,
  nhintegrations,
  quickcheck-instances,
  text,
  uuid,
}:
let
  frameworkDependencies = [
    nhcore
    nhintegrations
  ];
  commonDependencies = frameworkDependencies ++ [
    aeson
    base
    bytestring
    text
    uuid
  ];
in
mkDerivation {
  pname = "neoctl";
  inherit src version;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = commonDependencies;
  executableHaskellDepends = commonDependencies;
  testHaskellDepends = commonDependencies ++ [
    QuickCheck
    hspec
    quickcheck-instances
  ];
  testToolDepends = [ hspec-discover ];

  # Cabal's executable and module directories share a name on case-insensitive filesystems.
  preBuild = lib.optionalString stdenv.buildPlatform.isDarwin ''
    mkdir -p dist/build/neoctl
  '';
  doHaddock = false;
  license = lib.licenses.mit;
  mainProgram = "neoctl";
  passthru = {
    neoRuntimeDeps = [ ];
  };
}
