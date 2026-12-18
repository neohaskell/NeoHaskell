{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
  nh-integration-openrouter,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
    nh-integration-openrouter
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
