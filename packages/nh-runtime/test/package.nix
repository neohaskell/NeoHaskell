{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-runtime,
  nhcore,
}:
{
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
    nh-runtime
    nhcore
  ];
  testToolDepends = [ hspec-discover ];
  isLibrary = false;
  # A check has no library or executable for Cabal to install.
  installPhase = ''
    mkdir -p "$out"
    cp dist/test/*.log "$out/"
  '';
}
