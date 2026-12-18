{
  base,
  hspec,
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
}
