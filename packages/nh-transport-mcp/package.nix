{
  aeson,
  base,
  bytestring,
  hspec,
  nh-contracts,
  nh-foundations,
  nh-schema,
  nh-th,
  process,
  text,
}:
{
  libraryHaskellDepends = [
    aeson
    base
    bytestring
    nh-contracts
    nh-foundations
    nh-schema
    nh-th
    text
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
    process
  ];
}
