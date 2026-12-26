{ pkgs }:
let
  inherit (pkgs) lib;
  cabalVersion =
    cabalFile:
    let
      matches = map (builtins.match "version:[ \t]*([0-9]+(\\.[0-9]+)*)[ \t]*") (
        lib.splitString "\n" (builtins.readFile cabalFile)
      );
      version = lib.findFirst (
        match: match != null
      ) (throw "Missing version in ${toString cabalFile}") matches;
    in
    builtins.head version;
in
assert pkgs.haskellPackages.ghc.version == "9.10.3";
pkgs.haskellPackages.extend (
  final: _prev:
  let
    packageWith =
      recipeArgs: pname: root: paths:
      let
        expression = import (root + "/package.nix");
        inputs = builtins.intersectAttrs (builtins.functionArgs expression) (final // { inherit pkgs; });
        recipe = expression (inputs // recipeArgs);
        applyOverrides = drv: if recipe ? overrideAttrs then drv.overrideAttrs recipe.overrideAttrs else drv;
      in
      applyOverrides (final.mkDerivation (
        {
          inherit pname;
          version = cabalVersion (root + "/${pname}.cabal");
          src = lib.fileset.toSource {
            inherit root;
            fileset = lib.fileset.unions (map (path: root + "/${path}") paths);
          };
          doHaddock = false;
          license = lib.licenses.asl20;
          passthru.neoRuntimeDeps = [ ];
        }
        // lib.optionalAttrs (inputs ? hspec-discover) {
          preCheck = "export HSPEC_OPTIONS=--fail-on=empty";
        }
        // builtins.removeAttrs recipe [ "overrideAttrs" ]
      ));
    package = packageWith { };
    coreTests = live: packageWith { inherit live; } "nhcore-tests" ../core/tests ([
      "nhcore-tests.cabal"
      "test"
    ] ++ (if live then [
      "test-auth"
      "test-service"
    ] else [
      "test-auth-dns"
      "test-core"
      "test-integration"
      "test-worker-queue"
    ]));
    testbed = libraryOnly: packageWith { inherit libraryOnly; } "nhtestbed" ../testbed [
      "LICENSE"
      "launcher"
      "nhtestbed.cabal"
      "spec-demo"
      "src"
      "test-datetime-schema"
      "test-erasure"
    ];
  in
  {
    neoctl = package "neoctl" ../neoctl [
      "launcher"
      "neoctl.cabal"
      "src"
      "tests"
    ];
    nh-auth = package "nh-auth" ../packages/nh-auth [
      "nh-auth.cabal"
      "src"
      "test"
    ];
    nh-contracts = package "nh-contracts" ../packages/nh-contracts [
      "nh-contracts.cabal"
      "src"
      "test"
    ];
    nh-contracts-test-kit = package "nh-contracts-test-kit" ../packages/nh-contracts-test-kit [
      "nh-contracts-test-kit.cabal"
      "src"
      "test"
    ];
    nh-event-store-postgres = package "nh-event-store-postgres" ../packages/nh-event-store-postgres [
      "nh-event-store-postgres.cabal"
      "src"
      "test"
    ];
    nh-file-upload = package "nh-file-upload" ../packages/nh-file-upload [
      "nh-file-upload.cabal"
      "src"
      "test"
    ];
    nh-file-upload-postgres = package "nh-file-upload-postgres" ../packages/nh-file-upload-postgres [
      "nh-file-upload-postgres.cabal"
      "src"
      "test"
    ];
    nh-file-upload-s3 = package "nh-file-upload-s3" ../packages/nh-file-upload-s3 [
      "nh-file-upload-s3.cabal"
      "src"
      "test"
    ];
    nh-file-upload-test-kit = package "nh-file-upload-test-kit" ../packages/nh-file-upload-test-kit [
      "nh-file-upload-test-kit.cabal"
      "src"
      "test"
    ];
    nh-file-upload-web = package "nh-file-upload-web" ../packages/nh-file-upload-web [
      "nh-file-upload-web.cabal"
      "src"
      "test"
    ];
    nh-foundations = package "nh-foundations" ../packages/nh-foundations [
      "nh-foundations.cabal"
      "src"
      "test"
    ];
    nh-http = package "nh-http" ../packages/nh-http [
      "nh-http.cabal"
      "src"
      "test"
    ];
    nh-integration-acs = package "nh-integration-acs" ../packages/nh-integration-acs [
      "Integration"
      "LICENSE"
      "nh-integration-acs.cabal"
      "test"
    ];
    nh-integration-audio-transcribe = package "nh-integration-audio-transcribe" ../packages/nh-integration-audio-transcribe [
      "Integration"
      "LICENSE"
      "nh-integration-audio-transcribe.cabal"
      "test"
    ];
    nh-integration-azure-ai = package "nh-integration-azure-ai" ../packages/nh-integration-azure-ai [
      "Integration"
      "LICENSE"
      "nh-integration-azure-ai.cabal"
      "test"
    ];
    nh-integration-brevo = package "nh-integration-brevo" ../packages/nh-integration-brevo [
      "Integration"
      "LICENSE"
      "nh-integration-brevo.cabal"
      "test"
    ];
    nh-integration-command-router = package "nh-integration-command-router" ../packages/nh-integration-command-router [
      "Integration"
      "LICENSE"
      "nh-integration-command-router.cabal"
      "test"
    ];
    nh-integration-ocr-ai = package "nh-integration-ocr-ai" ../packages/nh-integration-ocr-ai [
      "Integration"
      "LICENSE"
      "nh-integration-ocr-ai.cabal"
      "test"
    ];
    nh-integration-openrouter = package "nh-integration-openrouter" ../packages/nh-integration-openrouter [
      "Integration"
      "LICENSE"
      "nh-integration-openrouter.cabal"
      "test"
    ];
    nh-integration-oura = package "nh-integration-oura" ../packages/nh-integration-oura [
      "Integration"
      "LICENSE"
      "nh-integration-oura.cabal"
      "test"
    ];
    nh-integration-pdf = package "nh-integration-pdf" ../packages/nh-integration-pdf [
      "Integration"
      "LICENSE"
      "nh-integration-pdf.cabal"
      "test"
    ];
    nh-integration-video = package "nh-integration-video" ../packages/nh-integration-video [
      "Integration"
      "LICENSE"
      "nh-integration-video.cabal"
      "test"
    ];
    nh-launcher = package "nh-launcher" ../packages/nh-launcher [
      "nh-launcher.cabal"
      "src"
      "test"
    ];
    nh-postgres = package "nh-postgres" ../packages/nh-postgres [
      "nh-postgres.cabal"
      "src"
      "test"
    ];
    nh-query-store-postgres = package "nh-query-store-postgres" ../packages/nh-query-store-postgres [
      "nh-query-store-postgres.cabal"
      "src"
      "test"
    ];
    nh-runtime = package "nh-runtime" ../packages/nh-runtime [
      "nh-runtime.cabal"
      "src"
      "test/internal"
    ];
    nh-runtime-tests = package "nh-runtime-tests" ../packages/nh-runtime/test [
      "Main.hs"
      "Service"
      "nh-runtime-tests.cabal"
    ];
    nh-schema = package "nh-schema" ../packages/nh-schema [
      "nh-schema.cabal"
      "src"
      "test"
    ];
    nh-th = package "nh-th" ../packages/nh-th [
      "nh-th.cabal"
      "src"
    ];
    nh-th-tests = package "nh-th-tests" ../packages/nh-th/test [
      "Main.hs"
      "Parity"
      "nh-th-tests.cabal"
    ];
    nh-transport-cli = package "nh-transport-cli" ../packages/nh-transport-cli [
      "nh-transport-cli.cabal"
      "src"
      "test"
    ];
    nh-transport-mcp = package "nh-transport-mcp" ../packages/nh-transport-mcp [
      "nh-transport-mcp.cabal"
      "src"
      "test"
    ];
    nh-transport-web = package "nh-transport-web" ../packages/nh-transport-web [
      "nh-transport-web.cabal"
      "src"
      "test"
    ];
    nhcore =
      (package "nhcore" ../core [
        "LICENSE"
        "core"
        "nhcore.cabal"
      ]).overrideAttrs (old: lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
        outputs = old.outputs ++ [ "dev" ];
        postInstall = (old.postInstall or "") + ''
          moveToOutput lib/links "$dev"
          for dylib in "$out"/lib/ghc-*/lib/*/*.dylib; do
            install_name_tool -delete_rpath "$out/lib/links" "$dylib"
          done
        '';
      });
    nhintegrations = package "nhintegrations" ../integrations [
      "Integration"
      "LICENSE"
      "nhintegrations.cabal"
      "test"
    ];
    nhcore-tests = coreTests false;
    nhcore-live-tests = coreTests true;
    nhtestbed = testbed false;
    nhtestbed-fixture-library = testbed true;
  }
)
