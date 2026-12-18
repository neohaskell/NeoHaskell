{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
  nh-schema,
  nh-th,
  nh-transport-web,
}:
{
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
    nh-schema
    nh-th
    nh-transport-web
  ];
  testToolDepends = [ hspec-discover ];
  isLibrary = false;
  # A check has no library or executable for Cabal to install.
  installPhase = ''
    mkdir -p "$out"
    cp dist/test/*.log "$out/"
  '';
}
