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
        in
        {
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

            # No package outputs: the build of gdext runs Godot, so the package is
            # built in the development shell only.
            autoWire = [
              "checks"
              "devShells"
            ];

            devShell = {
              enable = true;
              hlsCheck.enable = true;
              hoogle = true;

              # `setup-depends` of the build-type: Hooks packages
              extraLibraries = hp: { inherit (hp) aeson Cabal-hooks; };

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
