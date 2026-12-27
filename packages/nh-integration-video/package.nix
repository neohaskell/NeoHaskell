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
  testToolDepends = [
    hspec-discover
    (pkgs.lib.getBin pkgs.ffmpeg-headless)
    pkgs.python3
  ];
  postCheck = ''
    grep -Fx 'Integration.Video.ExtractAudio' dist/test/*-nh-integration-video-test.log
  '';
  passthru.neoRuntimeDeps = [ pkgs.ffmpeg-headless ];
}
