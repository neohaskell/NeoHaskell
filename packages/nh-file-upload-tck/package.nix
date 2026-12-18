{
  base,
  hspec,
  nh-contracts,
  nh-contracts-tck,
  nh-file-upload,
  nh-foundations,
  nhcore,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-contracts-tck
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
}
