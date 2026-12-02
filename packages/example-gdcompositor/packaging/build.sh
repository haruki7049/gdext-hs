#!/usr/bin/env bash
# Builds a distributable game from /repo (read-only) into /out.
set -euo pipefail

work=$(mktemp -d)
# Work on a copy, without the artifacts built on the host
tar -C /repo --exclude=dist-newstyle --exclude=dist-game --exclude=.godot --exclude='*.so' \
	-cf - cabal.project packages | tar -C "$work" -xf -
project=$work/packages/example-gdcompositor
bin=$project/godot/bin/linux

cd "$project/haskell"
cabal build all
plugin=$(cabal list-bin gdcompositor:gdcompositor-plugin)
cp "$plugin" "$bin/"

# Bundle every dependency except the ones the host has to provide:
# - glibc, which cannot be bundled apart from the dynamic loader
# - the Vulkan loader, which has to be the one of the host, where the drivers are.
#   Godot loads it before this plugin anyway.
ldd "$plugin" | awk '$3 ~ /^\//{print $3}' |
	grep -vE '/(libc|libm|librt|libdl|libpthread|libutil|libresolv|libvulkan)\.so' |
	while read -r lib; do cp -L "$lib" "$bin/"; done
# $ORIGIN is expanded by the dynamic loader, not by the shell
# shellcheck disable=SC2016
for f in "$bin"/*.so*; do patchelf --set-rpath '$ORIGIN' "$f"; done

# Whatever is left over must come from the host. Say what it is, and fail on
# anything which is neither glibc nor the Vulkan loader, since the game would not
# start on a system without it.
echo "Libraries which the host has to provide:"
unexpected=0
for f in "$bin"/*.so*; do
	LD_LIBRARY_PATH='' ldd "$f" | awk '/=>/ && $3 !~ /^\/.*\/godot\/bin\/linux\// {print $1}'
done | sort -u | while read -r name; do
	echo "  $name"
done
if LD_LIBRARY_PATH='' ldd "$bin/libgdcompositor-plugin.so" | grep -q 'not found'; then
	LD_LIBRARY_PATH='' ldd "$bin/libgdcompositor-plugin.so" | grep 'not found' >&2
	unexpected=1
fi
[ "$unexpected" = 0 ] || {
	echo "build: a library is neither bundled nor provided by the host" >&2
	exit 1
}

# The file names depend on the toolchain, so generate the list here
{
	printf '\n[dependencies]\n\nlinux.x86_64 = {\n'
	for f in "$bin"/*.so*; do
		name=${f##*/}
		[ "$name" = libgdcompositor-plugin.so ] || printf '"res://bin/linux/%s" : "",\n' "$name"
	done
	printf '}\n'
} >>"$project/godot/gdcompositor.gdextension"

cd "$project/godot"
# Without the extension list, Godot crashes on the first import of a project
# whose extension registers a class (godotengine/godot#111645)
mkdir .godot
echo 'res://gdcompositor.gdextension' >.godot/extension_list.cfg
godot --headless --path . --import
godot --headless --path . --export-release Linux /out/gdcompositor.x86_64
