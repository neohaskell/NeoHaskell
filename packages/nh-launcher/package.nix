{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
  nh-runtime,
  nhcore,
}:
{
  libraryHaskellDepends = [
    base
    nh-foundations
    nh-runtime
    nhcore
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
    nh-runtime
  ];
  testToolDepends = [ hspec-discover ];
}
