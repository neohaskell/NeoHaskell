{
  base,
  bytestring,
  case-insensitive,
  hspec,
  hspec-discover,
  http-types,
  network,
  network-uri,
  nh-contracts,
  nh-contracts-test-kit,
  nh-file-upload,
  nh-file-upload-test-kit,
  nh-file-upload-web,
  nh-foundations,
  nh-http,
  nh-runtime,
  nh-transport-web,
  nhcore,
  wai,
  warp,
}:
{
  libraryHaskellDepends = [
    base
    network-uri
    nh-contracts
    nh-file-upload
    nh-foundations
    nh-http
  ];
  # The matching flake check runs the test kit with a private test environment.
  doCheck = false;
  testHaskellDepends = [
    base
    bytestring
    case-insensitive
    hspec
    http-types
    network
    network-uri
    nh-contracts
    nh-contracts-test-kit
    nh-file-upload
    nh-file-upload-test-kit
    nh-file-upload-web
    nh-foundations
    nh-http
    nh-runtime
    nh-transport-web
    nhcore
    wai
    warp
  ];
  testToolDepends = [ hspec-discover ];
}
