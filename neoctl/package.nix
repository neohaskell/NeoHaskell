{
  pkgs,
  QuickCheck,
  aeson,
  base,
  bytestring,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-contracts-test-kit,
  nh-foundations,
  nh-launcher,
  nh-runtime,
  nh-schema,
  nh-th,
  nh-transport-web,
  nhcore,
  nhintegrations,
  quickcheck-instances,
  text,
  uuid,
}:
{
  libraryHaskellDepends = [
    aeson
    base
    bytestring
    nh-contracts
    nh-foundations
    nh-launcher
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    nhintegrations
    text
    uuid
  ];
  testHaskellDepends = [
    QuickCheck
    aeson
    base
    bytestring
    hspec
    nh-contracts
    nh-contracts-test-kit
    nh-foundations
    nh-launcher
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    nhintegrations
    quickcheck-instances
    text
    uuid
  ];
  testToolDepends = [ hspec-discover ];
  isExecutable = true;
  # Darwin otherwise retains links to every test dependency in $out/lib/links.
  enableSharedLibraries = false;
  # Keep the application library private to the build.
  installPhase = ''
    install -Dm755 dist/build/neoctl/neoctl "$out/bin/neoctl"
  '';
  executableHaskellDepends = [
    aeson
    base
    bytestring
    nh-contracts
    nh-foundations
    nh-launcher
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    nhintegrations
    text
    uuid
  ];
  mainProgram = "neoctl";
  license = pkgs.lib.licenses.mit;
  preBuild = pkgs.lib.optionalString pkgs.stdenv.buildPlatform.isDarwin ''
    mkdir -p dist/build/neoctl
  '';
}
