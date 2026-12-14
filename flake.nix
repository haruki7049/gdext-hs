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

          # The packages which are buildable on Linux only
          linuxOnly = [
            "hswlroots"
            "hswlroots-tests"
            "gdcompositor"
            "vr-sandbox"
          ];

          # Plays an example of the game, or a smoke test of `packages/smoketest-*`,
          # in a window-less Godot with the library which Nix has built, and checks
          # that its smoke test passes and that Godot exits normally: the builder
          # runs with pipefail, so a crash on the way out fails the check too. The
          # project is copied, as Godot writes into it. A smoke test of
          # `packages/smoketest-*` needs no variable.
          smokeCheck =
            {
              name,
              package,
              library,
              gdextension,
              variable ? "",
              flags ? "",
              directory ? "example-${name}",
            }:
            let
              setVariable = lib.optionalString (variable != "") "${variable}=1";
            in
            pkgs.runCommand "smoke-${name}"
              {
                nativeBuildInputs = [ pkgs.godotPackages_4_5.godot ];
              }
              ''
                export HOME=$TMPDIR
                cp -R ${inputs.self}/packages/${directory}/godot project
                chmod -R u+w project
                mkdir -p project/bin/linux project/.godot
                cp "$(find ${package}/lib -name '${library}')" project/bin/linux/
                # Without the extension list, Godot crashes on the first import of a
                # project whose extension registers a class (godotengine/godot#111645).
                echo 'res://${gdextension}' >project/.godot/extension_list.cfg
                godot --headless --path project --import
                ${setVariable} godot --headless ${flags} --path project --quit-after 100000 2>&1 | tee log
                grep -qF '[SMOKE] PASS' log
                touch $out
              '';

          # Loads the files of every package with HLS, as an editor does, except
          # Setup.hs and SetupHooks.hs, which belong to no component, and the
          # plugin/Extension.hs of the examples, whose Template Haskell splice makes
          # HLS link the foreign wrappers of gdext, which it cannot. The packages
          # which are buildable on Linux only are left out on other systems.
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
                  gdext gdext-codegen gdext-tests example-echo-hello/haskell example-tetris/haskell \
                  smoketest-signal-arguments/haskell \
                  smoketest-unicode-names/haskell \
                  smoketest-inheritance/haskell \
                  smoketest-script-callables/haskell \
                  smoketest-held-objects/haskell \
                  smoketest-early-init/haskell \
                  ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "hswlroots hswlroots-tests example-gdcompositor/haskell example-vr-sandbox/haskell"} \
                  >>cabal.project
                # The test suites of the examples are in the packages of the examples.
                printf 'tests: True\n' >>cabal.project

                files=$(find \
                  packages/gdext/src packages/gdext-codegen/src packages/gdext-tests/test \
                  packages/example-echo-hello/haskell/src packages/example-tetris/haskell/src \
                  packages/example-tetris/haskell/test packages/smoketest-signal-arguments/haskell/src \
                  packages/smoketest-unicode-names/haskell/src \
                  packages/smoketest-inheritance/haskell/src \
                  packages/smoketest-script-callables/haskell/src \
                  packages/smoketest-held-objects/haskell/src \
                  packages/smoketest-early-init/haskell/src \
                  ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "packages/hswlroots/src packages/hswlroots-tests/test packages/example-gdcompositor/haskell/src packages/example-gdcompositor/haskell/test packages/example-vr-sandbox/haskell/src packages/example-vr-sandbox/haskell/test"} \
                  -name '*.hs')

                # HLS runs cabal through a script which it writes to its cache, and
                # which starts with /usr/bin/env, which the sandbox does not offer.
                # It keeps a script which is already there, so let a first run write
                # it, and patch it.
                haskell-language-server packages/gdext-codegen/src/ObjectCache.hs >/dev/null 2>&1 || true
                patchShebangs --build "$HOME/.cache/hie-bios"

                haskell-language-server $files
                touch $out
              '';
        in
        {
          # Build every package, and run its test suite, in `nix flake check`, and
          # play the examples which have a smoke test. The packages in `linuxOnly`
          # and the smoke tests are for Linux only.
          checks =
            lib.mapAttrs' (n: v: lib.nameValuePair "build-${n}" v) (
              lib.filterAttrs (
                n: _: pkgs.stdenv.hostPlatform.isLinux || !(builtins.elem n linuxOnly)
              ) self'.packages
            )
            # The check with HLS is left out for now. ghcide sometimes writes the
            # .hi file of a module without its .hie file, and then HLS fails on the
            # files which import that module. See
            # https://github.com/haruki7049/gdext-hs/pull/70#issuecomment-7623923960.
            # // {
            #   default-hls = hlsCheck;
            # }
            // lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
              smoke-tetris = smokeCheck {
                name = "tetris";
                package = self'.packages.tetris;
                library = "libtetris-plugin.so";
                gdextension = "tetris.gdextension";
                variable = "TETRIS_SMOKE";
              };
              smoke-vr-sandbox = smokeCheck {
                name = "vr-sandbox";
                package = self'.packages.vr-sandbox;
                library = "libvr-sandbox-plugin.so";
                gdextension = "vr-sandbox.gdextension";
                variable = "VR_SANDBOX_SMOKE";
                flags = "--xr-mode off";
              };
              smoke-signal-arguments = smokeCheck {
                name = "signal-arguments";
                directory = "smoketest-signal-arguments";
                package = self'.packages.smoketest-signal-arguments;
                library = "libsmoketest-signal-arguments-plugin.so";
                gdextension = "signal-arguments.gdextension";
              };
              smoke-unicode-names = smokeCheck {
                name = "unicode-names";
                directory = "smoketest-unicode-names";
                package = self'.packages.smoketest-unicode-names;
                library = "libsmoketest-unicode-names-plugin.so";
                gdextension = "unicode-names.gdextension";
              };
              smoke-inheritance = smokeCheck {
                name = "inheritance";
                directory = "smoketest-inheritance";
                package = self'.packages.smoketest-inheritance;
                library = "libsmoketest-inheritance-plugin.so";
                gdextension = "inheritance.gdextension";
              };
              smoke-script-callables = smokeCheck {
                name = "script-callables";
                directory = "smoketest-script-callables";
                package = self'.packages.smoketest-script-callables;
                library = "libsmoketest-script-callables-plugin.so";
                gdextension = "script-callables.gdextension";
              };
              smoke-held-objects = smokeCheck {
                name = "held-objects";
                directory = "smoketest-held-objects";
                package = self'.packages.smoketest-held-objects;
                library = "libsmoketest-held-objects-plugin.so";
                gdextension = "held-objects.gdextension";
              };
              smoke-early-init = smokeCheck {
                name = "early-init";
                directory = "smoketest-early-init";
                package = self'.packages.smoketest-early-init;
                library = "libsmoketest-early-init-plugin.so";
                gdextension = "early-init.gdextension";
              };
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

            # The C libraries and tools which hswlroots, its tests and gdcompositor need
            # at build time.
            settings.hswlroots.custom = withCLibraries;
            settings.hswlroots-tests.custom = withCLibraries;
            # gdcompositor makes images with Vulkan.
            settings.gdcompositor.custom = withCLibraries;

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
