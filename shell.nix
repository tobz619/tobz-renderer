{ pkgs
, shell-dir
}:

let
  pname = shell-dir;
  haskell-packages = pkgs.haskellPackages;

in

haskell-packages.shellFor {
  pname = "game-engine";

  version = "0.0.1";

  src = ./.;

  packages = hpkgs: [ (hpkgs.callPackage ./game-engine.nix { }) ];

  buildInputs = (with haskell-packages; [
    haskell-language-server
    cabal-install
    cabal2nix
    stack
    hie-bios
    sdl2
    eventlog2html
    threadscope
    hs-speedscope
    profiteur
  ]) ++ (with pkgs; [
    bashInteractive
    zlib
    sdl2-compat
    go
    nss
    openssl
    sqlitebrowser
    caddy
    xcaddy
    libllvm
    clang
    xxd
    wasmtime
  ]);

  shellHook = '' 
    echo "... updating ${pname}.nix ..."
    ${pkgs.cabal2nix}/bin/cabal2nix . > ${pname}.nix  
    export SHELL=/run/current-system/sw/bin/bash
  '';


  distribution_nixpkgs_datadir = toString ./distribution-nixpkgs;
}
