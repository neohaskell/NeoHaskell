{
  aeson,
  base,
  hspec,
  hspec-discover,
  bytestring,
  containers,
  crypton,
  hashable,
  memory,
  network-uri,
  nh-foundations,
  nh-schema,
}:
{
  libraryHaskellDepends = [
    aeson
    base
    bytestring
    containers
    crypton
    hashable
    memory
    network-uri
    nh-foundations
    nh-schema
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
