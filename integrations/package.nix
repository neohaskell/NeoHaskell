{
  base,
  hspec,
  hspec-discover,
  http-types,
  nh-auth,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-http,
  nh-schema,
  wai,
  warp,
}:
{
  libraryHaskellDepends = [
    base
    nh-auth
    nh-contracts
    nh-foundations
    nh-http
    nh-schema
  ];
  # The flake runs this suite separately so Warp and the test kit stay out of
  # the production library's Darwin dynamic-library directory.
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    http-types
    nh-auth
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
    nh-http
    nh-schema
    wai
    warp
  ];
  testToolDepends = [ hspec-discover ];
}
