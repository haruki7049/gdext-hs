#!/usr/bin/env bash
# Builds a distributable game from /repo (read-only) into /out.
set -euo pipefail

work=$(mktemp -d)
# Work on a copy, without the artifacts built on the host
tar -C /repo --exclude=dist-newstyle --exclude=dist-game --exclude=.godot --exclude='*.so' \
	-cf - cabal.project packages | tar -C "$work" -xf -
project=$work/packages/example-vr-sandbox
bin=$project/godot/bin/linux

# cabal solves the dependencies of every package of the project, whatever it is
# asked to build, so the project of the copy lists only what the game needs. The
# others (hswlroots and gdcompositor) need libraries which this image does not have.
cat >"$work/cabal.project" <<'PROJECT'
packages:
  ./packages/gdext
  ./packages/gdext-codegen
  ./packages/example-vr-sandbox/haskell
PROJECT

cd "$project/haskell"
cabal build all
plugin=$(cabal list-bin vr-sandbox:vr-sandbox-plugin)
cp "$plugin" "$bin/"

# Bundle every dependency except the ones that belong to glibc itself
ldd "$plugin" | awk '$3 ~ /^\//{print $3}' |
	grep -vE '/(libc|libm|librt|libdl|libpthread)\.so' |
	while read -r lib; do cp -L "$lib" "$bin/"; done
# $ORIGIN is expanded by the dynamic loader, not by the shell
# shellcheck disable=SC2016
for f in "$bin"/*.so*; do patchelf --set-rpath '$ORIGIN' "$f"; done

# The file names depend on the toolchain, so generate the list here
{
	printf '\n[dependencies]\n\nlinux.x86_64 = {\n'
	for f in "$bin"/*.so*; do
		name=${f##*/}
		[ "$name" = libvr-sandbox-plugin.so ] || printf '"res://bin/linux/%s" : "",\n' "$name"
	done
	printf '}\n'
} >>"$project/godot/vr-sandbox.gdextension"

cd "$project/godot"
# Without the extension list, Godot crashes on the first import of a project
# whose extension registers a class (godotengine/godot#111645)
mkdir .godot
echo 'res://vr-sandbox.gdextension' >.godot/extension_list.cfg
godot --headless --xr-mode off --path . --import
godot --headless --xr-mode off --path . --export-release Linux /out/vr-sandbox.x86_64
