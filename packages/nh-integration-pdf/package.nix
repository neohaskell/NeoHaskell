{
  pkgs,
  base,
  directory,
  hspec,
  hspec-discover,
  nh-contracts,
  nh-foundations,
}:
{
  libraryHaskellDepends = [
    base
    directory
    nh-contracts
    nh-foundations
  ];
  testHaskellDepends = [
    base
    directory
    hspec
    nh-contracts
    nh-foundations
  ];
  testToolDepends = [ hspec-discover ];
  passthru.neoRuntimeDeps = [ pkgs.poppler-utils ];
  postPatch = ''
    substituteInPlace Integration/Pdf/ExtractText/Internal.hs \
      --replace-fail 'defaultPdftotext = "pdftotext"' 'defaultPdftotext = "${pkgs.poppler-utils}/bin/pdftotext"' \
      --replace-fail 'defaultPdfinfo = "pdfinfo"' 'defaultPdfinfo = "${pkgs.poppler-utils}/bin/pdfinfo"'
  '';
  postCheck = ''
    env -i PATH="" dist/build/nh-integration-pdf-test/nh-integration-pdf-test
  '';
}
