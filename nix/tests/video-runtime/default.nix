let
  flake = builtins.getFlake (toString ../../..);
  system = builtins.currentSystem;
  pkgs = flake.legacyPackages.${system};
  inherit (pkgs) lib;
  project = package: flake.lib.mkNeoProject {
    inherit system package;
    packages = [ ];
  };
  withVideo = project ({
    mkDerivation,
    base,
    nh-contracts,
    nh-foundations,
    nh-integration-video,
  }:
  let
    extractor = mkDerivation {
      pname = "neo-video-extractor-fixture";
      version = "0.1.0";
      src = ./extractor;
      libraryHaskellDepends = [
        base
        nh-contracts
        nh-foundations
        nh-integration-video
      ];
      license = lib.licenses.asl20;
    };
  in
  mkDerivation {
    pname = "neo-video-runtime-fixture";
    version = "0.1.0";
    src = ./app;
    isLibrary = false;
    isExecutable = true;
    executableHaskellDepends = [
      base
      nh-foundations
      extractor
    ];
    license = lib.licenses.asl20;
  });
  withoutVideo = project ({ neoctl }: neoctl);
  videoClosure = pkgs.closureInfo { rootPaths = [ withVideo.package ]; };
  plainClosure = pkgs.closureInfo { rootPaths = [ withoutVideo.package ]; };
  ffmpeg = lib.getBin pkgs.ffmpeg-headless;
in
pkgs.runCommand "neo-video-runtime-check" { } ''
  "${ffmpeg}/bin/ffmpeg" -nostdin -v error \
    -f lavfi -i 'color=c=blue:s=64x64:r=10:d=1' \
    -f lavfi -i 'sine=frequency=440:sample_rate=48000:duration=1' \
    -map 0:v:0 -map 1:a:0 -t 1 -c:v mpeg4 -c:a aac input.mp4

  "${pkgs.coreutils}/bin/env" -i PATH="" \
    "${withVideo.package}/bin/neo-video-runtime-fixture" "$PWD/input.mp4" "$PWD/output.wav"
  "${pkgs.python3}/bin/python3" "${./validate-wav.py}" output.wav

  "${pkgs.gnugrep}/bin/grep" -Fxq "${ffmpeg}" "${videoClosure}/store-paths"
  test -s "${plainClosure}/store-paths"
  if "${pkgs.gnugrep}/bin/grep" -Fxq "${ffmpeg}" "${plainClosure}/store-paths"; then
    echo "FFmpeg leaked into the packaged neoctl closure" >&2
    exit 1
  fi
  mkdir "$out"
  printf '%s\n' 'Extracted a valid WAV with an empty PATH. Packaged neoctl has no FFmpeg.' > "$out/result"
''
