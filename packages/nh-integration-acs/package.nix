{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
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
    nh-contracts
    nh-foundations
    nhintegrations
  ];
  testToolDepends = [ hspec-discover ];
}
