{
  description = "My personal website";
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.05";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        hPkgs =
          pkgs.haskell.packages."ghc984"; # matches Stackage lts-23.25 in stack.yaml

        # Include only Haskell build files so images/, posts/, _site/, _cache/,
        # etc. are never copied into the Nix store or invalidate `site` builds.
        siteSrc = pkgs.lib.fileset.toSource {
          root = ./.;
          fileset = pkgs.lib.fileset.unions [
            ./danvonk.cabal
            (pkgs.lib.fileset.fileFilter (file: file.hasExt "hs") ./src)
          ];
        };

        # nixpkgs nixos-25.05 ships hakyll-images 1.3.0, which changed the
        # signature of `ensureFit` (DynamicImage -> WithMetadata DynamicImage).
        # Pin 1.2.1 to match stack.yaml while keeping all heavy deps cached.
        hakyll-images-1_2_1 = hPkgs.callCabal2nix "hakyll-images" (pkgs.fetchzip {
          url = "https://hackage.haskell.org/package/hakyll-images-1.2.1/hakyll-images-1.2.1.tar.gz";
          sha256 = "1p6f01wv4ckcy63bk3p99cwradfg3mnlxlsrxhr3x2v5qvhg6hhx";
        }) { };

        # Build the Hakyll `site` executable from nixpkgs binary-cached deps and
        # wrap it with UTF-8 locale data so Unicode/© works on non-NixOS Linux.
        sitePkg = pkgs.haskell.lib.overrideCabal
          (pkgs.haskell.lib.justStaticExecutables
            (hPkgs.callCabal2nix "danvonk" siteSrc {
              hakyll-images = hakyll-images-1_2_1;
            }))
          (old: {
            buildTools = (old.buildTools or [ ]) ++ [ pkgs.makeWrapper ];
            postInstall = (old.postInstall or "") + ''
              wrapProgram "$out/bin/site" \
                --set LANG "C.UTF-8" \
                --set LC_ALL "C.UTF-8"${pkgs.lib.optionalString pkgs.stdenv.isLinux '' \
                --set LOCALE_ARCHIVE "${pkgs.glibcLocalesUtf8}/lib/locale/locale-archive"''}
            '';
          });

        myDevTools = [
          hPkgs.ghc # GHC compiler in the desired version (will be available on PATH)
          # hPkgs.ghcid # Continuous terminal Haskell compile checker
          hPkgs.ormolu # Haskell formatter
          hPkgs.hlint # Haskell codestyle checker
          hPkgs.haskell-language-server # LSP server for editor
          hPkgs.implicit-hie # auto generate LSP hie.yaml file from cabal
          # hPkgs.retrie # Haskell refactoring tool
          hPkgs.cabal-install
          stack-wrapped
          pkgs.zlib # External C library needed by some Haskell packages
          pkgs.pkg-config
        ];

        # Wrap Stack to work with our Nix integration. We don't want to modify
        # stack.yaml so non-Nix users don't notice anything.
        # - no-nix: We don't want Stack's way of integrating Nix.
        # --system-ghc    # Use the existing GHC on PATH (will come from this Nix file)
        # --no-install-ghc  # Don't try to install GHC if no matching GHC found on PATH
        stack-wrapped = pkgs.symlinkJoin {
          name = "stack"; # will be available as the usual `stack` in terminal
          paths = [ pkgs.stack ];
          buildInputs = [ pkgs.makeWrapper ];
          postBuild = ''
            wrapProgram $out/bin/stack \
              --add-flags "\
                --no-nix \
                --system-ghc \
                --no-install-ghc \
              "
          '';
        };
      in {
        packages = {
          default = sitePkg;
          site = sitePkg;
        };

        devShells.default = pkgs.mkShell {
          buildInputs = myDevTools;

          # LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
          # Make external Nix c libraries like zlib known to GHC, like
          # pkgs.haskell.lib.buildStackProject does
          # https://github.com/NixOS/nixpkgs/blob/d64780ea0e22b5f61cd6012a456869c702a72f20/pkgs/development/haskell-modules/generic-stack-builder.nix#L38
          LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath myDevTools;
        };
      });
}
