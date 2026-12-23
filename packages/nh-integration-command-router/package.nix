{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-integration-openrouter,
  nh-schema,
  nhintegrations,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
    nh-integration-openrouter
    nh-schema
    nhintegrations
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
    nh-integration-openrouter
    nh-schema
    nhintegrations
  ];
  testToolDepends = [ hspec-discover ];
}
