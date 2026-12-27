{
  base,
  hspec,
  nh-contracts-test-kit,
  nh-contracts,
  nh-foundations,
  nh-runtime,
  nh-schema,
  nh-th,
  optparse-applicative,
  process,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
    nh-runtime
    nh-schema
    nh-th
    optparse-applicative
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts-test-kit
    nh-contracts
    nh-foundations
    nh-schema
    process
  ];
}
