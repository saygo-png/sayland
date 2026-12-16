{
  inputs = {
    treefmt-nix.url = "github:numtide/treefmt-nix";
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-compat.follows = "";
      };
    };
    niceHaskell = {
      url = "github:saygo-png/nice-nixpkgs-haskell";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    systems = {
      url = "path:./nix/systems.nix";
      flake = false;
    };
  };

  outputs = {
    nixpkgs,
    systems,
    niceHaskell,
    treefmt-nix,
    git-hooks,
    self,
    ...
  }: let
    pkgsFor = nixpkgs.lib.genAttrs (import systems) (system: import nixpkgs {inherit system;});
    eachSystem = f: nixpkgs.lib.genAttrs (import systems) (system: f system pkgsFor.${system});
    treefmtFor = eachSystem (_system: pkgs: treefmt-nix.lib.evalModule pkgs ./nix/treefmt.nix);
    # The package built to run its tests: plain for the tests, or with the dejafu flag for the race tests.
    testedFor = eachSystem (system: pkgs: dejafu:
      pkgs.callPackage ./nix/package.nix {
        niceHaskell = niceHaskell.outputs.niceHaskell.${system};
        doCheck = true;
        inherit dejafu;
      });
    # The commit hook. Not a check, as the formatting and hlint checks check the same.
    preCommitFor = eachSystem (system: pkgs:
      git-hooks.lib.${system}.run {
        package = pkgs.prek;
        src = ./.;
        hooks.custom-treefmt = {
          enable = true;
          entry = "${self.formatter.${system}}/bin/treefmt";
          excludes = ["nix/cabal.nix" "nix/cabal-dejafu.nix"];
          require_serial = true;
          package = self.formatter.${system};
        };
        hooks.hlint = {
          enable = true;
          # hlint only applies the --ignore-glob of .hlint.yaml to files it finds itself, not to the files it is given.
          excludes = ["^test/"];
        };
      });
  in {
    packages = eachSystem (system: pkgs: let
      sayland = pkgs.callPackage ./nix/package.nix {niceHaskell = niceHaskell.outputs.niceHaskell.${system};};
    in {
      inherit sayland;
      default = sayland;
    });

    checks = eachSystem (system: pkgs: let
      # The package, built with its tests run. The check is an empty file that refers to nothing, so having it does not
      # keep the package, and the GHC it refers to.
      tested = name: dejafu: pkgs.runCommand name {package = testedFor.${system} dejafu;} "touch $out";
    in {
      tests = tested "tests" false;
      races = tested "races" true;
      hlint = pkgs.runCommand "hlint" {nativeBuildInputs = [pkgs.hlint];} ''
        cd ${./.}
        hlint .
        touch $out
      '';
      formatting = treefmtFor.${system}.config.build.check self;
      # The seams export the same, but for the last section of the dejafu one.
      seams = pkgs.runCommand "seams" {} ''
        exports() { sed -n '/^module/,/^) where/p' "$1" | sed '/-- \* Only here/,$d; /^) where/d; /^$/d'; }
        diff <(exports ${./seam/io/Sayland/Internal/Seam.hs}) <(exports ${./seam/dejafu/Sayland/Internal/Seam.hs})
        touch $out
      '';
    });

    formatter = eachSystem (system: _pkgs: treefmtFor.${system}.config.build.wrapper);

    devShells = eachSystem (system: pkgs: let
      ghcPackages = pkgs.haskell.packages.ghc912;
    in {
      default = pkgs.mkShell {
        inputsFrom = [self.packages.${system}.sayland.env];
        buildInputs = [pkgs.zlib];
        packages = [
          self.formatter.${system}
          pkgs.hlint
          pkgs.cabal-install # Uses pkgs as Cabal don't care about ghc and its cached in nixpkgs.
          ghcPackages.ghc
          ghcPackages.haskell-language-server
        ];
        shellHook = ''
          ${preCommitFor.${system}.shellHook}
        '';
      };

      # GHC with the packages the tests need, and cabal, to run them in CI with cabal's incremental builds.
      tests = pkgs.mkShell {
        inputsFrom = [(testedFor.${system} false).env];
        packages = [pkgs.cabal-install];
      };
      races = pkgs.mkShell {
        inputsFrom = [(testedFor.${system} true).env];
        packages = [pkgs.cabal-install];
      };

      # Minimum for building the docs. For CI.
      docs = pkgs.mkShell {
        packages = [
          pkgs.cabal-install
          ghcPackages.ghc
        ];
      };
    });
  };
}
