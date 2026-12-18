{
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-file-upload,
  nh-foundations,
  nhcore,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-contracts-test-kit
    nh-file-upload
    nh-foundations
    nhcore
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-file-upload
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
