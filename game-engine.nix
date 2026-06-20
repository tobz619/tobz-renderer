{ mkDerivation, array, async, base, bytestring, containers, dlist
, flatparse, hmatrix, lib, linear, megaparsec, mtl, parallel
, primitive, random, sdl2, stm, text, time, utf8-string, vector
}:
mkDerivation {
  pname = "game-engine";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    array async base bytestring containers dlist flatparse hmatrix
    linear megaparsec mtl parallel primitive random sdl2 stm text time
    utf8-string vector
  ];
  executableHaskellDepends = [ base ];
  license = "unknown";
}
