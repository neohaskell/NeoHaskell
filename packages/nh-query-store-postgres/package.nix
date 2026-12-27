{
  pkgs,
  base,
  hasql,
  hasql-pool,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-postgres,
  nh-runtime,
  nhcore,
  uuid,
}:
{
  libraryHaskellDepends = [
    base
    hasql
    hasql-pool
    nh-contracts
    nh-foundations
    nh-postgres
    nh-runtime
    uuid
  ];
  # The matching flake check runs the test kit with a private test environment.
  doCheck = false;
  testHaskellDepends = [
    base
    hasql
    hasql-pool
    hspec
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
    nh-postgres
    nh-runtime
    nhcore
    uuid
  ];
  testToolDepends = [
    hspec-discover
    pkgs.postgresql
  ];
}
