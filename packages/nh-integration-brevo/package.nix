{
  base,
  hspec,
  hspec-discover,
  nh-foundations,
  nhintegrations,
}:
{
  libraryHaskellDepends = [
    base
    nh-foundations
    nhintegrations
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-foundations
    nhintegrations
  ];
  testToolDepends = [ hspec-discover ];
}
