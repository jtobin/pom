{
  description = "A simple pomodoro timer for the terminal.";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        exe = "pom";

        pkgs  = import nixpkgs { inherit system; };
        hlib  = pkgs.haskell.lib;
        hpkgs = pkgs.haskellPackages.extend (new: old: {
          ${exe} = new.callCabal2nix exe ./. { };
        });

        ghc   = hpkgs.ghc;
        cabal = hpkgs.cabal-install;
      in
        {
          packages.default = hlib.justStaticExecutables hpkgs.${exe};

          devShells.default = hpkgs.shellFor {
            packages = p: [ p.${exe} ];

            buildInputs = [
              cabal
            ];

            shellHook = ''
              PS1="[${exe}] \w$ "
              echo "entering ${system} shell, using"
              echo "ghc:   $(${ghc}/bin/ghc --version)"
              echo "cabal: $(${cabal}/bin/cabal --version)"
            '';
          };
        }
      );
}
