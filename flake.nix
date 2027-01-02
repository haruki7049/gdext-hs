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
          # The extension of a build for profiling is a shared library, so it needs the
          # profiling libraries of the dynamic way (`p_dyn`), which nixpkgs builds only
          # with `--enable-profiling-shared`.
          profilingShared =
            drv:
            pkgs.haskell.lib.overrideCabal drv (old: {
              enableLibraryProfiling = true;
              enableSharedLibraries = true;
              configureFlags = (old.configureFlags or [ ]) ++ [ "--enable-profiling-shared" ];
            });

          # The build of gdext runs Godot to dump the GDExtension API.
          gdextWithGodot =
            drv:
            drv.overrideAttrs (old: {
              nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.godotPackages_4_5.godot ];
              preBuild = "export HOME=$TMPDIR\n" + (old.preBuild or "");
            });

          nativeBuildInputs = [
            pkgs.godotPackages_4_5.godot # Godot
            pkgs.nil # Nix LSP
            pkgs.just # Just task runner
          ];

          # The packages which are buildable on Linux only
          linuxOnly = [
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
              environment ? "",
              extraSetup ? "",
              postCheck ? "",
              directory ? "example-${name}",
            }:
            let
              setVariable = lib.optionalString (variable != "") "${variable}=1";
              setEnvironment = lib.optionalString (environment != "") environment;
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
                ${extraSetup}
                godot --headless --path project --import
                ${setEnvironment} ${setVariable} godot --headless ${flags} --path project --quit-after 100000 2>&1 | tee log
                grep -qF '[SMOKE] PASS' log
                ${postCheck}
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
                  smoketest-reload/haskell \
                  smoketest-rts-args/haskell \
                  smoketest-rts-default/haskell \
                  smoketest-profiling/haskell \
                  ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "example-vr-sandbox/haskell"} \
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
                  packages/smoketest-reload/haskell/src \
                  packages/smoketest-rts-args/haskell/src \
                  packages/smoketest-rts-default/haskell/src \
                  packages/smoketest-profiling/haskell/src \
                  ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "packages/example-vr-sandbox/haskell/src packages/example-vr-sandbox/haskell/test"} \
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
              # Two extensions written in Haskell, which share the runtime, in one
              # project: that of smoketest-unicode-names, and another one.
              smoke-two-extensions = smokeCheck {
                name = "two-extensions";
                directory = "smoketest-unicode-names";
                package = self'.packages.smoketest-unicode-names;
                library = "libsmoketest-unicode-names-plugin.so";
                gdextension = "unicode-names.gdextension";
                extraSetup = ''
                  cp ${inputs.self}/packages/smoketest-early-init/godot/early-init.gdextension project/
                  cp "$(find ${self'.packages.smoketest-early-init}/lib -name libsmoketest-early-init-plugin.so)" project/bin/linux/
                  echo 'res://early-init.gdextension' >>project/.godot/extension_list.cfg
                '';
              };
              # The editor is what reloads extensions, so the test is a plugin of it.
              smoke-reload = smokeCheck {
                name = "reload";
                directory = "smoketest-reload";
                package = self'.packages.smoketest-reload;
                library = "libsmoketest-reload-plugin.so";
                gdextension = "reload.gdextension";
                variable = "RELOAD_SMOKE";
                flags = "--editor";
              };
              smoke-rts-args = smokeCheck {
                name = "rts-args";
                directory = "smoketest-rts-args";
                package = self'.packages.smoketest-rts-args;
                library = "libsmoketest-rts-args-plugin.so";
                gdextension = "rts-args.gdextension";
                environment = "GHCRTS=\"-N3 -A8m\"";
              };
              smoke-rts-default = smokeCheck {
                name = "rts-default";
                directory = "smoketest-rts-default";
                package = self'.packages.smoketest-rts-default;
                library = "libsmoketest-rts-default-plugin.so";
                gdextension = "rts-default.gdextension";
              };
              smoke-profiling = smokeCheck {
                name = "profiling";
                directory = "smoketest-profiling";
                package = config.haskellProjects.profiling.outputs.packages.smoketest-profiling.package;
                library = "libsmoketest-profiling-plugin.so";
                gdextension = "profiling.gdextension";
                # Godot runs in the directory of the project, where the runtime system writes the profile.
                postCheck = ''
                  test -s project/gdextension.prof
                  grep -qF -- '-p -RTS' project/gdextension.prof
                '';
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

          # The same packages as the default project, built for profiling. Only the
          # checks use it: the packages which they run are wired by hand.
          haskellProjects.profiling = {
            basePackages = pkgs.haskell.packages.ghc912;
            autoWire = [ ];
            devShell.enable = false;

            settings.unliftio-core.custom = profilingShared;
            settings.gdext.custom = drv: profilingShared (gdextWithGodot drv);
            settings.smoketest-profiling.custom =
              drv:
              pkgs.haskell.lib.overrideCabal (profilingShared drv) (_: {
                # Link the profiling runtime system into the extension.
                enableExecutableProfiling = true;
                # The extension has the directory of the build in its RPATH, which
                # the audit of Nix refuses, and not the one of its library.
                preFixup = ''
                  library=$(find $out -name 'libHS*_p-ghc*.so' | head -n 1)
                  if [ -z "$library" ]; then
                    echo "no profiling library of the package in $out" >&2
                    exit 1
                  fi
                  libdir=$(dirname "$library")
                  for plugin in $(find $out -name '*-plugin.so'); do
                    rpath=$(patchelf --print-rpath $plugin | tr ':' '\n' | grep -v '^/build/' | paste -sd:)
                    patchelf --set-rpath "$libdir:$rpath" $plugin
                  done
                '';
              });
          };

          haskellProjects.default = {
            basePackages = pkgs.haskell.packages.ghc912;

            # The build of gdext runs Godot to dump the GDExtension API.
            settings.gdext-tests.check = true;

            settings.gdext.custom = gdextWithGodot;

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
                inherit nativeBuildInputs;
              };
            };
          };
        };
    };
}
