{
  pkgs,
  base,
  bytestring,
  hasql,
  hasql-pool,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
}:
{
  libraryHaskellDepends = [
    base
    bytestring
    hasql
    hasql-pool
    nh-contracts
    nh-foundations
  ];
  testHaskellDepends = [ base hspec nh-foundations ];
  testToolDepends = [ hspec-discover ];
  doCheck = false;
  librarySystemDepends = [ pkgs.libpq ];
  passthru.neoRuntimeDeps = [ pkgs.postgresql ];
}
