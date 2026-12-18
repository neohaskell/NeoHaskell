{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-http,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
    nh-http
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
