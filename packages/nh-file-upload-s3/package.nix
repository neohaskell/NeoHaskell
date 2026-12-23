{
  base,
  bytestring,
  case-insensitive,
  hspec,
  hspec-discover,
  http-types,
  network,
  network-uri,
  nh-contracts,
  nh-contracts-test-kit,
  nh-file-upload,
  nh-file-upload-test-kit,
  nh-file-upload-web,
  nh-foundations,
  nh-http,
  nh-runtime,
  nh-transport-web,
  nhcore,
  pkgs,
  wai,
  warp,
}:
{
  libraryHaskellDepends = [
    base
    network-uri
    nh-contracts
    nh-file-upload
    nh-foundations
    nh-http
  ];
  # The matching flake check runs the test kit with a private test environment.
  doCheck = false;
  testHaskellDepends = [
    base
    bytestring
    case-insensitive
    hspec
    http-types
    network
    network-uri
    nh-contracts
    nh-contracts-test-kit
    nh-file-upload
    nh-file-upload-test-kit
    nh-file-upload-web
    nh-foundations
    nh-http
    nh-runtime
    nh-transport-web
    nhcore
    wai
    warp
  ];
  testToolDepends = [ hspec-discover ];
}
// pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
  # The pinned Haskell builder normally routes dylibs through $out/lib/links.
  # On rebuild GHC and ld fingerprint the temporary prefix before Nix restores it.
  # Use the builder's original dependency paths without installing dist/build.
  enableSeparateIntermediatesOutput = true;
  doInstallIntermediates = false;
  overrideAttrs = old: {
    outputs = pkgs.lib.remove "intermediates" old.outputs;
  };

  # Darwin ranlib otherwise records the build user's UID in the archive index.
  preFixup = "export RANLIB=\"$RANLIB -D\"";
}
