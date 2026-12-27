{
  pkgs,
  live ? false,
  QuickCheck,
  aeson,
  async,
  base,
  base64-bytestring,
  bytestring,
  case-insensitive,
  containers,
  contravariant-extras,
  crypton,
  crypton-connection,
  data-default,
  deepseq,
  dir-traverse,
  directory,
  dotenv,
  fast-logger,
  file-embed,
  filepath,
  ghc-prim,
  hashable,
  hasql,
  hasql-notifications,
  hasql-pool,
  hasql-th,
  hspec,
  hspec-discover,
  http-client,
  http-client-tls,
  http-conduit,
  http-types,
  insert-ordered-containers,
  iproute,
  jose,
  lens,
  list-t,
  megaparsec,
  memory,
  monad-loops,
  network,
  network-uri,
  nh-auth,
  nh-contracts,
  nh-contracts-test-kit,
  nh-event-store-postgres,
  nh-file-upload,
  nh-file-upload-s3,
  nh-file-upload-test-kit,
  nh-file-upload-web,
  nh-foundations,
  nh-http,
  nh-postgres,
  nh-query-store-postgres,
  nh-runtime,
  nh-schema,
  nh-th,
  nh-transport-cli,
  nh-transport-mcp,
  nh-transport-web,
  nhcore,
  openapi3,
  opt-env-conf,
  optparse-applicative,
  pretty-simple,
  prettyprinter,
  process,
  quickcheck-instances,
  random,
  regex-tdfa,
  safe-coloured-text,
  scientific,
  should-not-typecheck,
  stm,
  stm-containers,
  strict,
  string-interpolate,
  stringsearch,
  template-haskell,
  text,
  text-manipulate,
  time,
  tls,
  transformers,
  unagi-chan,
  unix,
  uuid,
  vector,
  wai,
  wai-extra,
  warp,
  with-utf8,
  yaml,
}:
let
  liveSuites = [
    "nhcore-test"
    "nhcore-test-auth"
    "nhcore-test-service"
  ];
in
{
  isLibrary = false;
  testHaskellDepends = [
    QuickCheck
    aeson
    async
    base
    base64-bytestring
    bytestring
    case-insensitive
    containers
    contravariant-extras
    crypton
    crypton-connection
    data-default
    deepseq
    dir-traverse
    directory
    dotenv
    fast-logger
    file-embed
    filepath
    ghc-prim
    hashable
    hasql
    hasql-notifications
    hasql-pool
    hasql-th
    hspec
    http-client
    http-client-tls
    http-conduit
    http-types
    insert-ordered-containers
    iproute
    jose
    lens
    list-t
    megaparsec
    memory
    monad-loops
    network
    network-uri
    nh-contracts
    nh-contracts-test-kit
    nh-event-store-postgres
    nh-file-upload
    nh-file-upload-s3
    nh-file-upload-web
    nh-foundations
    nh-http
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    openapi3
    opt-env-conf
    optparse-applicative
    pretty-simple
    prettyprinter
    process
    quickcheck-instances
    random
    regex-tdfa
    safe-coloured-text
    scientific
    should-not-typecheck
    stm
    stm-containers
    strict
    string-interpolate
    stringsearch
    template-haskell
    text
    text-manipulate
    time
    tls
    transformers
    unagi-chan
    unix
    uuid
    vector
    wai
    wai-extra
    warp
    with-utf8
    yaml
  ] ++ pkgs.lib.optionals live [
    nh-auth
    nh-file-upload-test-kit
    nh-postgres
    nh-query-store-postgres
    nh-transport-cli
    nh-transport-mcp
  ];
  testToolDepends = [
    hspec-discover
  ] ++ pkgs.lib.optionals (!live) [
    pkgs.python3
    (if pkgs.stdenv.hostPlatform.isDarwin then pkgs.darwin.adv_cmds.ps else pkgs.procps)
  ];
  prePatch = ''
    awk -v live=${if live then "1" else "0"} -v suites=" ${toString liveSuites} " '
      /^[^[:space:]]/ {
        printLine = $1 != "test-suite" || live == (index(suites, " " $2 " ") > 0)
      }
      printLine
    ' nhcore-tests.cabal > selected.cabal
    mv selected.cabal nhcore-tests.cabal
  '';
  configureFlags = [ "--disable-optimization" ];
  installPhase =
    if live then ''
      for suite in ${toString liveSuites}; do
        install -Dm755 "dist/build/$suite/$suite" "$out/bin/$suite"
      done
    '' else ''
      mkdir -p "$out"
      cp dist/test/*.log "$out/"
    '';
} // pkgs.lib.optionalAttrs live {
  checkPhase = "true";
}
