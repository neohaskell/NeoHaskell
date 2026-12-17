{
  pkgs,
  base,
  bytestring,
  hasql,
  hasql-pool,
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
  librarySystemDepends = [ pkgs.libpq ];
  passthru.neoRuntimeDeps = [ pkgs.postgresql ];
}
