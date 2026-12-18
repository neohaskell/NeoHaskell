{
  base,
  bytestring,
  case-insensitive,
  crypton-connection,
  hspec,
  hspec-discover,
  http-client,
  http-client-tls,
  http-conduit,
  http-types,
  nh-foundations,
  tls,
  wai,
  warp,
}:
{
  libraryHaskellDepends = [
    base
    bytestring
    case-insensitive
    crypton-connection
    http-client
    http-client-tls
    http-conduit
    http-types
    nh-foundations
    tls
  ];
  testHaskellDepends = [ base hspec http-types nh-foundations wai warp ];
  doCheck = false;
  testToolDepends = [ hspec-discover ];
}
