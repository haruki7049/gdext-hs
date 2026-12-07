# AGENTS.md

Guidance for agents working in this repository. Do not copy the README here;
read [README.md](README.md) for the packages, the supported versions and the
getting-started steps.

## Project overview

gdext-hs provides Haskell bindings to Godot's GDExtension. The packages live
under `packages/`; the table in the README describes each of them.

## Environment

Enter the development shell with `nix develop` (or direnv) at the root of the
repository. It provides Godot 4.5 and the other tools of the project.

## Commands

```sh
# Build everything
cabal build all

# Run all the tests
cabal test all

# Run all the checks of the flake, which build the examples and run smoke tests
nix flake check

# Format the files of the repository
nix fmt
```

CI runs `nix flake check` (see `.github/workflows/ci.yml`).

## Formatting and lint

Format with `nix fmt` after changing files. Do not call the formatters one by
one. `nix fmt` runs treefmt, which `flake.nix` configures with `ormolu`,
`cabal-fmt`, `hlint`, `nixfmt`, `actionlint`, `mdformat`, `shellcheck` and
`shfmt`.

## Pitfalls

- Changing the `GODOT` environment variable does not make cabal regenerate
  `gdext`. Use a separate `--builddir` for each Godot version when you compare
  versions.
- The default `cabal.project` includes examples which require `base >=4.21.3`.
  To build with an older GHC, use a project file that lists only `gdext`,
  `gdext-codegen` and `gdext-tests`.
- Do not use functions that exist only in `base` 4.20 or later, such as
  `foldl'` from `Prelude`, so that the older GHC versions stay supported.

## Git and pull requests

- Follow Conventional Commits (`feat:`, `fix:`, `refactor:`, `docs:`, `build:`,
  `style:`, `test:`), optionally with a scope.
- Work on a topic branch; do not push to `main` directly.
- Merging a pull request is left to the human maintainer.
