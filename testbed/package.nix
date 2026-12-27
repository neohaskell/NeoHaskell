{
  pkgs,
  libraryOnly ? false,
  QuickCheck,
  base,
  hspec,
  hspec-discover,
  nh-auth,
  nh-contracts,
  nh-contracts-test-kit,
  nh-event-store-postgres,
  nh-file-upload,
  nh-file-upload-postgres,
  nh-file-upload-s3,
  nh-file-upload-web,
  nh-foundations,
  nh-http,
  nh-integration-ocr-ai,
  nh-integration-openrouter,
  nh-integration-pdf,
  nh-launcher,
  nh-postgres,
  nh-runtime,
  nh-schema,
  nh-th,
  nh-transport-web,
  nhcore,
  nhintegrations,
}:
{
  libraryHaskellDepends = [
    base
    nh-auth
    nh-contracts
    nh-event-store-postgres
    nh-file-upload
    nh-file-upload-postgres
    nh-file-upload-s3
    nh-file-upload-web
    nh-foundations
    nh-http
    nh-integration-ocr-ai
    nh-integration-openrouter
    nh-integration-pdf
    nh-launcher
    nh-postgres
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    nhintegrations
  ];
  testHaskellDepends = [
    QuickCheck
    base
    hspec
    nh-auth
    nh-contracts
    nh-contracts-test-kit
    nh-event-store-postgres
    nh-file-upload
    nh-file-upload-postgres
    nh-file-upload-s3
    nh-file-upload-web
    nh-foundations
    nh-http
    nh-integration-pdf
    nh-launcher
    nh-postgres
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    nhintegrations
  ];
  testToolDepends = [ hspec-discover ];
  isExecutable = !libraryOnly;
  # Darwin otherwise retains links to every test dependency in $out/lib/links.
  enableSharedLibraries = false;
  executableHaskellDepends = [
    base
    nh-auth
    nh-contracts
    nh-event-store-postgres
    nh-file-upload
    nh-file-upload-postgres
    nh-file-upload-s3
    nh-file-upload-web
    nh-foundations
    nh-http
    nh-integration-pdf
    nh-launcher
    nh-postgres
    nh-runtime
    nh-schema
    nh-th
    nh-transport-web
    nhcore
    nhintegrations
  ];
  passthru.neoRuntimeDeps = [
    (pkgs.lib.getBin pkgs.curl)
    pkgs.python3
  ];
} // (if libraryOnly then {
  buildTarget = "lib:nhtestbed";
  doCheck = false;
  enableLibraryProfiling = false;
} else {
  # Keep the application library private to the build.
  installPhase = ''
    install -Dm755 dist/build/nhtestbed/nhtestbed "$out/bin/nhtestbed"
    install -Dm755 dist/build/nhoauthtestbed/nhoauthtestbed "$out/bin/nhoauthtestbed"
  '';
})
