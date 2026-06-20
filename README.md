# tobz-renderer
A pure Haskell CPU renderer with the goal of getting as fast as possible by learning and applying good graphics and memory techniques.

## How to run/develop

### Run: Cabal full speed
```bash
$ cabal run project-file=cabal.project.local game-engine
```

### Run: Cabal profiling
```bash
$ cabal run project-file=cabal.project.prof game-engine-profile
```

### Develop: Nix with flakes
```bash
$ nix develop
```

### Develop: Nix without flakes
Edit shell.nix to make the `pkgs` input fetch from the same tarball hash as found in the `nixpkgs` input for flake.nix  
```
$ nix-shell
```

### Develop: Cabal + ghcup
This project is currently being made with GHC 9.10.3 and the .cabal file and cabal should hopefully be enough to run it.
