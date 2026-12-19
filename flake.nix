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

      cabalFor = pkgs: pkgs.haskellPackages.cabal-install_3_14_2_0;

      libSrc = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions [
          ./ac-library-hs.cabal
          ./CHANGELOG.md
          ./LICENSE
          ./README.md
          ./benchmarks
          ./examples
          ./src
          ./test
        ];
      };

      hsFor =
        pkgs:
        pkgs.haskell.packages.ghc984.extend (
          final: _: {
            ac-library-hs = final.callCabal2nix "ac-library-hs" libSrc { };
            verify = final.callCabal2nix "verify" ./verify { };
          }
        );

      # GHC with every dependency of the cabal project, so `cabal` needs no Hackage access
      cabalShellFor =
        pkgs:
        {
          extraPackages ? [ ],
          shellHook ? "",
        }:
        (hsFor pkgs).shellFor {
          packages = p: [
            p.ac-library-hs
            p.verify
          ];
          doBenchmark = true;
          nativeBuildInputs = [ (cabalFor pkgs) ] ++ extraPackages;
          inherit shellHook;
        };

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

      verifyToolsFor = pkgs: [
        pkgs.online-judge-tools
        (pkgs.online-judge-verify-helper.overridePythonAttrs (old: {
          # `pkg_resources` was removed from setuptools
          postPatch = (old.postPatch or "") + ''
            sed -i \
              -e 's/^import pkg_resources$/import importlib.resources/' \
              -e 's/pkg_resources\.resource_string(_RESOURCE_PACKAGE, \([^)]*\))/importlib.resources.files(_RESOURCE_PACKAGE).joinpath(\1).read_bytes()/' \
              onlinejudge_verify/documentation/{build,main}.py
            ! grep -rn pkg_resources onlinejudge_verify
          '';
        }))
      ];
    in
    {
      packages = forEachSystem (pkgs: {
        default = pkgs.haskell.lib.dontCheck (hsFor pkgs).ac-library-hs;
        format = (treefmtFor pkgs).wrapper;
      });

      checks = forEachSystem (pkgs: {
        formatting = (treefmtFor pkgs).check self;
        cabal-check = pkgs.runCommand "cabal-check" { nativeBuildInputs = [ (cabalFor pkgs) ]; } ''
          cd ${libSrc}
          HOME=$TMPDIR cabal check
          touch $out
        '';
        test = pkgs.haskell.lib.doBenchmark (hsFor pkgs).ac-library-hs;
        doctest =
          pkgs.runCommand "doctest"
            {
              inherit (cabalShellFor pkgs { extraPackages = [ (hsFor pkgs).doctest ]; }) nativeBuildInputs;
            }
            ''
              export HOME=$TMPDIR NIX_GHC="$(command -v ghc)" NIX_GHC_LIBDIR="$(ghc --print-libdir)"
              # the default config adds Hackage, which cabal fetches even with `--offline`
              export CABAL_CONFIG=/dev/null
              cp -r --no-preserve=mode ${libSrc} src
              cd src
              printf 'packages: ./ac-library-hs.cabal\n' > cabal.project
              cabal repl --offline --with-ghc=doctest --repl-options='-w -Wdefault'
              touch $out
            '';
      });

      apps = forEachSystem (
        pkgs:
        let
          mkVerify = name: selectFiles: {
            type = "app";
            meta.description = "Run online judge verification (${name})";
            program = lib.getExe (
              pkgs.writeShellApplication {
                inherit name;
                runtimeInputs = verifyToolsFor pkgs ++ [
                  (cabalFor pkgs)
                  (hsFor pkgs).ghc
                  pkgs.coreutils
                  pkgs.fzf
                  pkgs.git
                ];
                text = ''
                  cd "$(git rev-parse --show-toplevel)/verify"
                  mapfile -t files < <(${selectFiles})
                  [[ ''${#files[@]} -gt 0 ]] || exit 0
                  touch "''${files[@]}"
                  oj-verify run "''${files[@]}" --tle 30 -j "$(nproc)"
                '';
              }
            );
          };
        in
        {
          verify = mkVerify "verify" "printf '%s\\n' app/*.hs | fzf -m --history .fzf-history";
          verify-all = mkVerify "verify-all" "printf '%s\\n' app/*.hs";
        }
      );

      devShells = forEachSystem (
        pkgs:
        let
          hs = hsFor pkgs;
        in
        {
          verify = cabalShellFor pkgs { extraPackages = verifyToolsFor pkgs; };
          default = cabalShellFor pkgs {
            extraPackages =
              verifyToolsFor pkgs
              ++ (with pkgs; [
                hs.haskell-language-server
                hs.hlint
                hs.doctest
                ghcid

                # Formatting
                (treefmtFor pkgs).wrapper
                haskellPackages.cabal-gild

                # CI tools
                zizmor

                # Git hooks
                hk
                pkl
              ]);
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
