{ withSystem, ... }:

{
  flake.nixosModules.default = { config, lib, pkgs, ... }:
    let
      pkg = withSystem pkgs.stdenv.hostPlatform.system ({ config, ... }: config.packages.hackage-server);
    in {
    imports = [ ./nixos-module.nix ];
    services.hackage-server.package = lib.mkDefault pkg;
  };

  perSystem = { system, lib, config, pkgs, ... }:
  let
    basePackages = pkgs.haskell.packages.ghc912;

    hackageUntilNixpkgsHas = name: version: hash:
      let nixpkgsVersion = basePackages.${name}.version;
      in assert lib.assertMsg (lib.versionOlder nixpkgsVersion version)
        "nixpkgs now ships ${name}-${nixpkgsVersion}; remove the ${name} override from nix/flake-module.nix";
      {
        source = pkgs.fetchzip {
          url = "https://hackage.haskell.org/package/${name}-${version}/${name}-${version}.tar.gz";
          inherit hash;
        };
      };

    # The files the Haskell build needs. Only these go into the build, so that
    # changes to nix/, flake.nix, etc. don't trigger a rebuild.
    projectFiles = let
      haskell = f: lib.hasSuffix ".hs" f.name;
    in lib.fileset.unions [
      ../cabal.project
      ../hackage-server.cabal
      ../LICENSE
      (lib.fileset.fileFilter haskell ../src)
      (lib.fileset.fileFilter haskell ../exes)
      (lib.fileset.fileFilter haskell ../benchmarks)
      ../tests # includes .hs, golden files, test tarballs, etc.
      ../datafiles
      ../libstemmer_c
      ../src/Distribution/Server/Util/NLP/LICENSE
    ];
  in
  {
    checks = {
      # Runs `fix-whitespace --check`, which reads `fix-whitespace.yaml` for
      # which files to check. To fix what it reports, run
      # `nix run .#fix-whitespace`.
      #
      # Its source is the build's files plus the other tracked files the yaml
      # covers, as a file set, so never untracked ones such as `dist-newstyle`.
      whitespace = let
        src = lib.fileset.toSource {
          root = ../.;
          fileset = lib.fileset.unions [
            projectFiles
            ../fix-whitespace.yaml
            ../.authorspellings
            ../.dockerignore
            ../.gitignore
            ../README.md
            ../cabal.haskell-ci
            ../old-hackage-download.sh
            ../old-hackage-import.sh
            ../rundocs.sh
            ../.github
            ../docs
            ../example-keys
          ];
        };
      in pkgs.runCommand "hackage-server-whitespace" {
        nativeBuildInputs = [ pkgs.haskellPackages.fix-whitespace ];
      } ''
        cd ${src}
        fix-whitespace --check
        touch $out
      '';
    } // lib.optionalAttrs pkgs.stdenv.isLinux {
      nixos-test = import ./test.nix {
        hackage-server = config.packages.hackage-server;
        inherit pkgs;
      };
    };

    # Fixes what the `whitespace` check reports, in place: runs
    # `fix-whitespace` at the top of the working tree. Unlike the check, this
    # also fixes untracked files that `fix-whitespace.yaml` covers.
    apps.fix-whitespace.program = pkgs.writeShellApplication {
      name = "hackage-server-fix-whitespace";
      runtimeInputs = [ pkgs.git pkgs.haskellPackages.fix-whitespace ];
      text = ''
        cd "$(git rev-parse --show-toplevel)"
        fix-whitespace
      '';
    };

    apps.default.program = pkgs.writeShellApplication {
      name = "run-hackage-server";
      runtimeInputs = [ config.packages.default ];
      text = ''
        if [ ! -d "state" ]; then
          hackage-server init --static-dir=datafiles --state-dir=state
        else
          echo "'state' state-dir already exists"
        fi
        hackage-server run \
          --static-dir=datafiles \
          --state-dir=state \
          --base-uri=http://127.0.0.1:8080 \
          --required-base-host-header=localhost:8080 \
          --user-content-uri=http://127.0.0.1:8080
      '';
    };

    apps.mirror-hackage-server.program = pkgs.writeShellApplication {
      name = "mirror-hackage-server";
      runtimeInputs = [ config.packages.default ];
      text = ''
        echo 'Copying packages from real Hackage Server into local Hackage Server.'
        echo 'This assumes the local Hackage Server uses default credentials;'
        echo 'otherwise, override in nix-default-servers.cfg'
        hackage-mirror nix-default-servers.cfg "$@"
      '';
    };

    packages.default = config.packages.hackage-server;

    haskellProjects.default = {
      inherit basePackages;
      projectRoot = lib.fileset.toSource {
        root = ../.;
        fileset = projectFiles;
      };
      settings = {
        hackage-server.check = false;

        Cabal-syntax = { super, ... }:
          { custom = _: super.Cabal-syntax_3_16_1_0; };
        Cabal = { super, ... }:
          { custom = _: super.Cabal_3_16_1_0; };

        sandwich.check = false;

        threads.check = false;

        unicode-data.check = false;
      };
      packages = {
        # https://community.flake.parts/haskell-flake/dependency#path
        # tls.source = "1.9.0";
        tar.source = "0.7.0.0";
        # Quadratic-time parsing and rendering of pathological markdown,
        # fixed in 0.3.0.1 (no advisory):
        # https://hackage.haskell.org/package/commonmark-0.3.2/changelog
        commonmark = hackageUntilNixpkgsHas "commonmark" "0.3.2"
          "sha256-3xRUMtgZ3c+dydJzPmV0LMM/uV4cEgE/r3R9N0oszMU=";
        # Footnote rendering without reference-cycle detection,
        # fixed in 0.2.7.2 (no advisory):
        # https://hackage.haskell.org/package/commonmark-extensions-0.2.8/changelog
        commonmark-extensions = hackageUntilNixpkgsHas "commonmark-extensions" "0.2.8"
          "sha256-GAx3kAny9uZ4kQ8XctYHeSIDe13bwF2J+bgnJCxyRpk=";
        # HSEC-2026-0011: quadratic-time encoding of large coefficients
        # https://github.com/haskell/security-advisories/blob/main/advisories/published/2026/HSEC-2026-0011.md
        # HSEC-2026-0012: out-of-bounds read comparing extreme exponents
        # https://github.com/haskell/security-advisories/blob/main/advisories/published/2026/HSEC-2026-0012.md
        scientific = hackageUntilNixpkgsHas "scientific" "0.3.10.0"
          "sha256-D8NC86EsnPP1YXcnziZy3OtkONWdXWAVQVUBpdO0LvA=";
        # HSEC-2026-0018: fromList leaks elements between calls
        # https://github.com/haskell/security-advisories/blob/main/advisories/published/2026/HSEC-2026-0018.md
        unordered-containers = hackageUntilNixpkgsHas "unordered-containers" "0.2.21.1"
          "sha256-Ra7HD9CCpZZddKoLzIXKILbiGCXKJEBOfK2JYUDd6Bw=";
      };
      devShell = {
        tools = hp: {
          inherit (pkgs)
            cabal-install
            ghc
            # https://github.com/haskell/hackage-server/pull/1219#issuecomment-1597140858
            # glibc
            icu67
            zlib
            openssl
            # cryptodev
            pkg-config
            brotli

            gd
            libpng
            libjpeg
            fontconfig
            freetype
            expat
          ;
        };
        hlsCheck.enable = false;
      };
    };
  };
}
