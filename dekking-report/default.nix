{ mkDerivation, aeson, aeson-pretty, autodocodec, base, blaze-html
, bytestring, containers, dekking-plugin, lib, optparse-applicative
, path, path-io, shakespeare, text
}:
mkDerivation {
  pname = "dekking-report";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson aeson-pretty autodocodec base blaze-html bytestring
    containers dekking-plugin optparse-applicative path path-io
    shakespeare text
  ];
  executableHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/dekking#readme";
  description = "Build coverage reports from dekking coverables and coverage data";
  license = "unknown";
  mainProgram = "dekking-report";
}
