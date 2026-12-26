{
  aeson,
  base,
  hashable,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
  nh-schema,
  nh-th,
  opt-env-conf,
  safe-coloured-text,
  template-haskell,
  transformers,
}:
{
  libraryHaskellDepends = [
    aeson
    base
    hashable
    nh-contracts
    nh-foundations
    nh-schema
    nh-th
    opt-env-conf
    safe-coloured-text
    template-haskell
    transformers
  ];
  doCheck = false;
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
}
