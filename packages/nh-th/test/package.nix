{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-schema,
  nh-th,
  nh-transport-web,
  opt-env-conf,
}:
{
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
    nh-schema
    nh-th
    nh-transport-web
    opt-env-conf
  ];
  testToolDepends = [ hspec-discover ];
  isLibrary = false;
  # A check has no library or executable for Cabal to install.
  installPhase = ''
    mkdir -p "$out"
    cp dist/test/*.log "$out/"
  '';
}
