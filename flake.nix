{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    haskell-flake.url = "github:srid/haskell-flake";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      imports = [
        inputs.treefmt-nix.flakeModule
        inputs.haskell-flake.flakeModule
      ];

      perSystem =
        {
          lib,
          pkgs,
          self',
          config,
          ...
        }:
        let
          nativeBuildInputs = [
            pkgs.godotPackages_4_5.godot # Godot
            pkgs.nil # Nix LSP
            pkgs.just # Just task runner
          ]
          ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            pkgs.pkg-config # Finds the C libraries behind hswlroots
            pkgs.wayland-scanner # Generates the header of xdg_shell at build time
          ];

          # C libraries of hswlroots, and of the images which example-gdcompositor makes
          # with Vulkan
          buildInputs = lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            pkgs.wlroots
            pkgs.wayland
            pkgs.wayland-protocols # The XML of xdg_shell
            pkgs.libxkbcommon
            pkgs.pixman
            pkgs.vulkan-headers
            pkgs.vulkan-loader
          ];

          # Gives a package the C libraries and tools of hswlroots
          withCLibraries =
            drv:
            drv.overrideAttrs (old: {
              nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ nativeBuildInputs;
              buildInputs = (old.buildInputs or [ ]) ++ buildInputs;
            });

          # Loads the files of every package but the examples with HLS, as an
          # editor does. hswlroots and its tests are buildable on Linux only.
          hlsCheck =
            pkgs.runCommandCC "default-hls"
              {
                # The C libraries are among the buildInputs, and the compiler of
                # runCommandCC is what finds their headers.
                inherit (config.haskellProjects.default.outputs.devShell) nativeBuildInputs buildInputs;
                # The sandbox has no network, and the development shell has every
                # dependency.
                CABAL_CONFIG = pkgs.writeText "cabal-config" "offline: True\n";
                LANG = "C.UTF-8";
              }
              ''
                export HOME=$TMPDIR
                cp -R ${inputs.self} project
                chmod -R u+w project
                cd project

                printf 'packages:\n' >cabal.project
                printf '  ./packages/%s\n' \
                  gdext gdext-codegen gdext-tests hswlroots hswlroots-tests >>cabal.project

                files=$(find \
                  packages/gdext/src packages/gdext/Setup.hs packages/gdext/SetupHooks.hs \
                  packages/gdext-codegen/src packages/gdext-tests/test \
                  packages/hswlroots/Setup.hs packages/hswlroots/SetupHooks.hs \
                  ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "packages/hswlroots/src packages/hswlroots-tests/test"} \
                  -name '*.hs')

                # HLS runs cabal through a script which it writes to its cache, and
                # which starts with /usr/bin/env, which the sandbox does not offer.
                # It keeps a script which is already there, so let a first run write
                # it, and patch it.
                haskell-language-server packages/gdext-codegen/src/ObjectCache.hs >/dev/null 2>&1 || true
                patchShebangs --build "$HOME/.cache/hie-bios"
                # The script of the cradle of Setup.hs and SetupHooks.hs of gdext
                patchShebangs --build hie-gdext-setup.sh

                haskell-language-server $files
                touch $out
              '';
        in
        {
          # Build every package but the examples, and run its test suite, in
          # `nix flake check`. The examples are left out until they are migrated
          # to the current API (#34). hswlroots and its tests are buildable on Linux
          # only.
          checks =
            lib.mapAttrs' (n: v: lib.nameValuePair "build-${n}" v) (
              lib.filterAttrs (
                n: _:
                !(builtins.elem n [
                  "echo-hello"
                  "gdcompositor"
                  "tetris"
                  "vr-sandbox"
                ])
                && (pkgs.stdenv.hostPlatform.isLinux || !(lib.hasPrefix "hswlroots" n))
              ) self'.packages
            )
            // {
              default-hls = hlsCheck;
            };

          treefmt = {
            projectRootFile = ".git/config";

            # Nix
            programs.nixfmt.enable = true;

            # Haskell
            programs.ormolu.enable = true;
            programs.cabal-fmt.enable = true;
            programs.hlint.enable = true;

            # GitHub Actions
            programs.actionlint.enable = true;

            # Markdown
            programs.mdformat.enable = true;
            # Keep the YAML front matter of agent skills (SKILL.md) intact
            programs.mdformat.plugins = ps: [ ps.mdformat-frontmatter ];

            # ShellScript
            programs.shellcheck.enable = true;
            programs.shfmt.enable = true;
          };

          haskellProjects.default = {
            basePackages = pkgs.haskell.packages.ghc912;

            # The build of gdext runs Godot to dump the GDExtension API.
            settings.gdext-tests.check = true;

            settings.gdext = {
              custom =
                drv:
                drv.overrideAttrs (old: {
                  nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.godotPackages_4_5.godot ];
                  preBuild = "export HOME=$TMPDIR\n" + (old.preBuild or "");
                });
            };

            # The C libraries and tools which hswlroots and its tests need at build
            # time.
            settings.hswlroots.custom = withCLibraries;
            settings.hswlroots-tests.custom = withCLibraries;

            devShell = {
              enable = true;
              hoogle = true;

              # `setup-depends` of the build-type: Hooks packages
              extraLibraries = hp: { inherit (hp) Cabal-hooks; };

              tools = hp: {
                hspec-discover = hp.hspec-discover; # Hspec test discover & runner tool
                hsc2hs = hp.hsc2hs;
                hlint = hp.hlint;
              };

              mkShellArgs = {
                inherit nativeBuildInputs buildInputs;
              };
            };
          };
        };
    };
}
