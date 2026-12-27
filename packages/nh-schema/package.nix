{
  aeson,
  base,
  hspec,
  hspec-discover,
  nh-foundations,
}:
{
  libraryHaskellDepends = [
    aeson
    base
    nh-foundations
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
