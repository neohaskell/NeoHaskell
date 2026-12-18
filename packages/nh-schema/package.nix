{
  aeson,
  base,
  hspec,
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
}
