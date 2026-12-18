{
  base,
  hspec,
  hspec-discover,
  http-types,
  nh-auth,
  nh-contracts,
  nh-foundations,
  nh-http,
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
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    http-types
    nh-auth
    nh-contracts
    nh-foundations
    wai
    warp
  ];
  testToolDepends = [ hspec-discover ];
}
