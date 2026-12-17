{
  pkgs,
  base,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
  nh-runtime,
}:
{
  libraryHaskellDepends = [
    base
    nh-contracts
    nh-foundations
  ];
  testHaskellDepends = [
    base
    hspec
    nh-contracts
    nh-foundations
    nh-runtime
  ];
  testToolDepends = [ hspec-discover ];
  passthru.neoRuntimeDeps = [ pkgs.ffmpeg-headless ];
  postPatch = ''
    substituteInPlace Integration/Video/ExtractAudio/Internal.hs \
      --replace-fail 'defaultFfmpeg = "ffmpeg"' 'defaultFfmpeg = "${pkgs.lib.getBin pkgs.ffmpeg-headless}/bin/ffmpeg"'
    substituteInPlace test/Integration/Video/ExtractAudioSpec.hs \
      --replace-fail 'mediaPython = "python3"' 'mediaPython = "${pkgs.python3}/bin/python3"'
  '';
  postCheck = ''
    env -i PATH="" dist/build/nh-integration-video-test/nh-integration-video-test
  '';
}
