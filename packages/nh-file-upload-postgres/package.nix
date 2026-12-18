{
  pkgs,
  base,
  hasql,
  hasql-pool,
  hspec,
  hspec-discover,
  mtl,
  nh-contracts,
  nh-contracts-tck,
  nh-file-upload,
  nh-file-upload-tck,
  nh-foundations,
  nh-postgres,
  nhcore,
}:
{
  libraryHaskellDepends = [
    base
    hasql
    hasql-pool
    mtl
    nh-contracts
    nh-file-upload
    nh-foundations
    nh-postgres
  ];
  # The matching flake check runs the TCK with a private test environment.
  doCheck = false;
  testHaskellDepends = [
    base
    hasql
    hasql-pool
    hspec
    mtl
    nh-contracts
    nh-contracts-tck
    nh-file-upload
    nh-file-upload-tck
    nh-foundations
    nh-postgres
    nhcore
  ];
  testToolDepends = [
    hspec-discover
    pkgs.postgresql
  ];
}
