{
  pkgs,
  base,
  bytestring,
  hasql,
  hasql-pool,
  hspec,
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
  doCheck = false;
  librarySystemDepends = [ pkgs.libpq ];
  passthru.neoRuntimeDeps = [ pkgs.postgresql ];
}
