#!/usr/bin/env bash
# Builds a distributable game from /repo (read-only) into /out.
set -euo pipefail

work=$(mktemp -d)
# Work on a copy, without the artifacts built on the host
tar -C /repo --exclude=dist-newstyle --exclude=dist-game --exclude=.godot --exclude='*.so' \
	-cf - cabal.project packages | tar -C "$work" -xf -
project=$work/packages/example-gdcompositor
bin=$project/godot/bin/linux

# cabal solves the dependencies of every package of the project, whatever it is
# asked to build, so the project of the copy lists only what the game needs. The
# others have libraries which this image does not have.
cat >"$work/cabal.project" <<'PROJECT'
packages:
  ./packages/gdext
  ./packages/gdext-codegen
  ./packages/hswlroots
  ./packages/example-gdcompositor/haskell
PROJECT
# The Cabal 3.18 which the packages need to build themselves (build-type: Hooks)
# only accepts a newer process than the one of the compiler of the base image, and
# the solver does not find that by itself once there are two such packages.
# The development shell has the same version. Every cabal command solves again, so
# the constraint is part of the project.
echo "constraints: any.process ==1.6.30.0" >"$work/cabal.project.local"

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
host_libs=$(for f in "$bin"/*.so*; do LD_LIBRARY_PATH='' ldd "$f"; done |
	awk -v dir="$bin" '/=>/ && index($3, dir "/") != 1 {print $1}' | sort -u)
echo "Libraries which the host has to provide:"
printf '  %s\n' "$host_libs"
unexpected=$(printf '%s\n' "$host_libs" |
	grep -vE '^(libc|libm|librt|libdl|libpthread|libutil|libresolv|libvulkan)\.so' || true)
if [ -n "$unexpected" ]; then
	echo "build: neither bundled nor expected from the host:" >&2
	printf '  %s\n' "$unexpected" >&2
	exit 1
fi

# The paths of data which a library has been built with must be the ones of the
# system the game runs on. The build prefix does not exist there.
if baked=$(strings -a "$bin"/*.so* | grep -E '/opt/deps/(etc|share/X11)'); then
	echo "build: a bundled library looks for its data in the build prefix:" >&2
	echo "$baked" | sort -u >&2
	exit 1
fi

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
