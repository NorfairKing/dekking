{ mkDerivation, base, lib }:
mkDerivation {
  pname = "dekking-value";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/dekking#readme";
  description = "Runtime coverage recording for code instrumented by dekking-plugin";
  license = "unknown";
}
