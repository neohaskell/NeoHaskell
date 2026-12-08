{ pkgs, frameworkSource, frameworkRevision }:
let
  starter = import ./hix.nix { inherit pkgs; };
  compiler = pkgs.haskell-nix.resolve-compiler-name starter.compiler-nix-name;
  basicsSubdir = pkgs.lib.optionalString
    (builtins.pathExists (frameworkSource + "/foundation/basics/nhbasics.cabal")) " foundation/basics";
  frameworkGitUrl = "https://github.com/neohaskell/neohaskell.git";
  ghc = pkgs.haskell-nix.compiler.${compiler};
  signDarwinBinaries = pkgs.darwin.autoSignDarwinBinariesHook;
  upstreamTools = pkgs.haskell-nix.tools compiler starter.shell.tools;
  upstreamHls = upstreamTools.haskell-language-server;
  hlsRuntimeLinks = "${upstreamHls.configFiles}/lib/links";
  darwinHls = pkgs.stdenvNoCC.mkDerivation {
    pname = "neo-haskell-language-server";
    inherit (upstreamHls) version;
    dontUnpack = true;
    dontStrip = true;
    nativeBuildInputs = [ pkgs.darwin.cctools signDarwinBinaries ];
    disallowedReferences = [ upstreamHls.configFiles ];

    installPhase = ''
      runHook preInstall
      mkdir -p "$out/bin" "$out/lib"
      install -m755 "${upstreamHls}/bin/haskell-language-server" "$out/bin/haskell-language-server"
      cp -RP "${hlsRuntimeLinks}/." "$out/lib/"
      install_name_tool -rpath "${hlsRuntimeLinks}" '@loader_path/../lib' "$out/bin/haskell-language-server"
      runHook postInstall
    '';

    doInstallCheck = true;
    installCheckPhase = ''
      runHook preInstallCheck
      "$out/bin/haskell-language-server" --version
      runHook postInstallCheck
    '';
  };
  tools = upstreamTools // pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
    haskell-language-server = darwinHls;
    hspec-discover = upstreamTools.hspec-discover.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ signDarwinBinaries ];
    });
  };
  packageModules = pkgs.lib.optional pkgs.stdenv.hostPlatform.isDarwin {
    packages = pkgs.lib.genAttrs [
      "autodocodec-nix"
      "autodocodec-schema"
      "hspec-core"
      "safe-coloured-text-layout"
      "string-interpolate"
      "validity-aeson"
      "validity-unordered-containers"
      "yaml"
    ] (_: { components.library.build-tools = [ signDarwinBinaries ]; });
  };
  hls = tools.haskell-language-server;
  hlsWrapper = upstreamHls.project.getComponent
    "haskell-language-server:exe:haskell-language-server-wrapper";
  editorTools = pkgs.runCommand "neo-editor-tools" { } ''
    mkdir -p "$out/bin"
    ln -s ${hlsWrapper}/bin/haskell-language-server-wrapper "$out/bin/"
    ln -s ${hls}/bin/haskell-language-server "$out/bin/haskell-language-server-${ghc.version}"
  '';

  docs = pkgs.haskell-nix.cabalProject' {
    src = builtins.path { path = ./toolchain-docs; name = "neo-toolchain-docs"; };
    compiler-nix-name = compiler;
    modules = packageModules;
    cabalProject = ''
      packages: *.cabal

      source-repository-package
        type: git
        location: ${frameworkGitUrl}
        tag: ${frameworkRevision}
        subdir: core${basicsSubdir}

      source-repository-package
        type: git
        location: ${frameworkGitUrl}
        tag: ${frameworkRevision}
        subdir: integrations

      constraints:
        hasql < 1.10,
        opt-env-conf < 0.11
    '';
    inputMap."${frameworkGitUrl}/${frameworkRevision}" = import ./framework-package-source.nix {
      inherit (pkgs) lib;
      inherit frameworkSource;
    };
  };
  docsGhc = (docs.shellFor {
    packages = ps: [ ps.neo-toolchain-docs ];
    tools.hoogle = "latest";
    withHoogle = true;
  }).ghc;
  hoogleTool = docs.tool "hoogle" "latest";
  toolProjects = pkgs.lib.mapAttrs (_: tool: tool.project) upstreamTools // {
    hoogle = hoogleTool.project;
  };
  hoogle = pkgs.runCommand "neo-hoogle" { } ''
    mkdir -p "$out/bin" "$out/share/doc"
    cp -P "${docsGhc}/bin/hoogle" "$out/bin/hoogle"
    ln -s ${pkgs.lib.getOutput "doc" ghc}/share/doc/ghc "$out/share/doc/ghc"
  '';

  bundle = pkgs.symlinkJoin {
    name = "neo-toolchain";
    paths = builtins.attrValues tools ++ [ ghc editorTools hoogle ];
    postBuild = ''
      mkdir -p "$out/share/neohaskell/plans" "$out/share/neohaskell/sources"
      ln -s ${ghc.src} "$out/share/neohaskell/plans/compiler-source"
      ln -s ${docs.roots} "$out/share/neohaskell/plans/haskell-nix"
      ln -s ${docs.plan-nix} "$out/share/neohaskell/plans/documentation"
      ${pkgs.lib.concatStringsSep "\n" (pkgs.lib.mapAttrsToList (name: project: ''
        ln -s ${project.plan-nix} "$out/share/neohaskell/plans/${name}"
        ln -s ${project.args.src} "$out/share/neohaskell/sources/${name}"
      '') toolProjects)}
      for tool in ghc cabal haddock hoogle hspec-discover hlint fourmolu haskell-language-server haskell-language-server-wrapper; do
        test -x "$out/bin/$tool"
      done
    '';
  };
in {
  inherit bundle compiler editorTools hoogle packageModules tools;
  toolVersions = starter.shell.tools;
}
