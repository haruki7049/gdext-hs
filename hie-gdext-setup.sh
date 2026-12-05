#!/usr/bin/env bash
# Gives HLS the GHC options of Setup.hs and SetupHooks.hs of gdext (see
# hie.yaml). They import gdext-codegen, so this builds it, into a build
# directory of its own, and names the package database of that build.
set -euo pipefail

builddir=$PWD/dist-newstyle/hie-gdext-setup
cabal build --builddir="$builddir" gdext-codegen >&2

# gdext-codegen has to be named by its unit id, which is the one of the unit HLS
# loads its files in. With -package=gdext-codegen, HLS failed to read an
# interface file of it.
printf '%s\n' \
	-ipackages/gdext \
	-XHaskell2010 \
	"-package-db=$builddir/packagedb/ghc-$(ghc --numeric-version)" \
	-package-id=gdext-codegen-0.1.0.0-inplace \
	-package=base \
	-package=Cabal \
	-package=Cabal-hooks \
	>"$HIE_BIOS_OUTPUT"
