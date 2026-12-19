{
  description = "ac-library-hs - Haskell port of ac-library for competitive programming n AtCoder";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      treefmt-nix,
    }:
    let
      inherit (nixpkgs) lib;
      forEachSystem =
        f: lib.genAttrs lib.systems.flakeExposed (system: f nixpkgs.legacyPackages.${system});

      hsFor = pkgs: pkgs.haskell.packages.ghc984;
      cabalFor = pkgs: pkgs.haskellPackages.cabal-install_3_14_2_0;

      treefmtEval = forEachSystem (
        pkgs:
        treefmt-nix.lib.evalModule pkgs {
          projectRootFile = "flake.nix";
          programs = {
            cabal-gild.enable = true;
            ormolu.enable = true;
          };
        }
      );
      treefmtFor = pkgs: treefmtEval.${pkgs.stdenv.hostPlatform.system}.config.build;
    in
    {
      packages = forEachSystem (pkgs: {
        default = lib.pipe ((hsFor pkgs).callCabal2nix "ac-library-hs" self { }) [
          pkgs.haskell.lib.dontCheck
          pkgs.haskell.lib.dontBenchmark
          pkgs.haskell.lib.doJailbreak
        ];
        format = (treefmtFor pkgs).wrapper;
      });

      checks = forEachSystem (pkgs: {
        formatting = (treefmtFor pkgs).check self;
        cabal-check = pkgs.runCommand "cabal-check" { nativeBuildInputs = [ (cabalFor pkgs) ]; } ''
          cd ${self}
          HOME=$TMPDIR cabal check
          touch $out
        '';
      });

      apps = forEachSystem (pkgs: {
        verify = {
          type = "app";
          meta = { };
          program = toString (
            pkgs.writeShellScript "verify" ''
              cd verify
              files="$(ls app/*.hs | ${pkgs.fzf}/bin/fzf -m --history .fzf-history)"
              touch $files
              oj-verify run $files --tle 30 -j $(nproc)
            ''
          );
        };
        verify-all = {
          type = "app";
          meta = { };
          program = toString (
            pkgs.writeShellScript "verify-all" ''
              cd verify
              touch app/*
              oj-verify run app/*.hs --tle 30 -j $(nproc)
            ''
          );
        };
      });

      devShells = forEachSystem (
        pkgs:
        let
          hs = hsFor pkgs;
        in
        {
          default = pkgs.mkShell {
            packages = with pkgs; [
              hs.ghc
              (cabalFor pkgs)
              hs.haskell-language-server
              hs.hlint
              hs.doctest
              ghcid

              # Verification
              online-judge-tools
              online-judge-verify-helper

              # Formatting
              (treefmtFor pkgs).wrapper
              haskellPackages.cabal-gild

              # CI tools
              pinact
              zizmor

              # Git hooks
              hk
              pkl
            ];
            shellHook = ''
              if git rev-parse --git-dir >/dev/null 2>&1 \
                && ! git config --get hook.hk-commit-msg.command >/dev/null; then
                hk install
              fi
            '';
          };
        }
      );

      formatter = forEachSystem (pkgs: (treefmtFor pkgs).wrapper);
    };
}
