{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
  nh-integration-openrouter,
  nhintegrations,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
    nh-integration-openrouter
    nhintegrations
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
    nh-integration-openrouter
    nhintegrations
  ];
  testToolDepends = [ hspec-discover ];
}
