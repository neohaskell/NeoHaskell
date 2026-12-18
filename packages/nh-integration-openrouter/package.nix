{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nhintegrations,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
    nhintegrations
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts-test-kit
    nh-foundations
    nhintegrations
  ];
  testToolDepends = [ hspec-discover ];
}
