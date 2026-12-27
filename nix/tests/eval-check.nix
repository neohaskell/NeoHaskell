let
  flake = builtins.getFlake (toString ../..);
  systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
  paths = builtins.mapAttrs (_: drv: drv.drvPath);
  check = system:
    let
      packages = flake.packages.${system};
      shells = flake.devShells.${system};
      project = args: flake.lib.mkNeoProject ({ inherit system; } // args);
      minimal = project { packages = [ ]; };
      core = project { };
      consumer = project {
        packages = [ ];
        package = { neoctl }: neoctl;
      };
      tools = map (tool: tool.pname) consumer.neoRuntimeDeps;
      required = names: attrs: builtins.all (name: builtins.hasAttr name attrs) names;
    in
    assert required [ "nhcore" "nhintegrations" "nhtestbed" "neo" "neoctl" "neo-installer" "neo-pair" ] packages;
    assert required [ "ci" "dev" "neo" ] shells;
    assert minimal.neoRuntimeDeps == [ ] && core.neoRuntimeDeps == [ ];
    assert consumer.package.drvPath == packages.neoctl.drvPath;
    assert !(builtins.elem "ffmpeg-headless" tools || builtins.elem "poppler-utils" tools);
    assert !(builtins.elem "postgresql" tools);
    {
      name = system;
      value = {
        packages = paths packages;
        devShells = paths shells;
        minimal = paths minimal.devShells;
        core = paths core.devShells;
        consumer = paths (consumer.devShells // { inherit (consumer) package; });
      };
    };
  results = builtins.listToAttrs (map check systems);
in
builtins.deepSeq results results
