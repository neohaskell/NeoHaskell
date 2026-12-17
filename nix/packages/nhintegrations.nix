{
  base,
  hspec,
  hspec-discover,
  http-types,
  nh-auth,
  nh-contracts,
  nh-contracts-tck,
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
  # The flake runs this suite separately so Warp and the TCK stay out of
  # the production library's Darwin dynamic-library directory.
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    http-types
    nh-auth
    nh-contracts
    nh-contracts-tck
    nh-foundations
    nh-http
    nh-schema
    wai
    warp
  ];
  testToolDepends = [ hspec-discover ];
}
