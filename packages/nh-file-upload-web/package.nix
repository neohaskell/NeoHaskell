{
  aeson,
  base,
  bytestring,
  crypton,
  hspec,
  hspec-discover,
  memory,
  nh-contracts,
  nh-file-upload,
  nh-foundations,
  nh-runtime,
}:
{
  libraryHaskellDepends = [
    aeson
    base
    bytestring
    crypton
    memory
    nh-contracts
    nh-file-upload
    nh-foundations
    nh-runtime
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-file-upload
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
