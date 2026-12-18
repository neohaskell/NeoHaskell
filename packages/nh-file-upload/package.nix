{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
  ];
  testHaskellDepends = [ base hspec nh-foundations ];
  doCheck = false;
  testToolDepends = [ hspec-discover ];
}
