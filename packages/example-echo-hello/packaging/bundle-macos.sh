#!/usr/bin/env bash
# Usage: bundle-macos.sh PLUGIN DEST
#
# Copies the plugin and every non-system dylib it needs into DEST, so that Godot
# can load the plugin without the build tree or the Nix store. The copies find
# each other through @loader_path, and are signed ad hoc, which arm64 macOS
# requires of every library it loads.
set -euo pipefail

plugin=$1
dest=$2
mkdir -p "$dest"

# Directories that @rpath may expand to, collected from the libraries visited
search_dirs=()

deps_of() { otool -L "$1" | tail -n +2 | awk '{print $1}'; }
rpaths_of() { otool -l "$1" | awk '/cmd LC_RPATH/ {getline; getline; print $2}'; }

resolve() {
	local dir
	for dir in "${search_dirs[@]}"; do
		if [ -f "$dir/$1" ]; then
			echo "$dir/$1"
			return 0
		fi
	done
	echo "bundle-macos: cannot resolve @rpath/$1" >&2
	return 1
}

copy_with_deps() {
	local src=$1 name dep r
	name=${src##*/}
	[ -e "$dest/$name" ] && return 0
	cp -L "$src" "$dest/$name"
	chmod u+w "$dest/$name"
	while read -r r; do search_dirs+=("$r"); done < <(rpaths_of "$src")
	while read -r dep; do
		case $dep in
		/usr/lib/* | /System/*) ;;
		@rpath/*)
			[ "${dep#@rpath/}" = "$name" ] || copy_with_deps "$(resolve "${dep#@rpath/}")"
			;;
		/*) copy_with_deps "$dep" ;;
		esac
	done < <(deps_of "$src")
}

copy_with_deps "$plugin"

for f in "$dest"/*.dylib; do
	name=${f##*/}
	install_name_tool -id "@rpath/$name" "$f"
	old_rpaths=$(rpaths_of "$f")
	while read -r r; do
		[ -n "$r" ] && install_name_tool -delete_rpath "$r" "$f"
	done <<<"$old_rpaths"
	install_name_tool -add_rpath @loader_path "$f"
	# Dependencies given by an absolute path, e.g. in the Nix store
	while read -r dep; do
		case $dep in
		/usr/lib/* | /System/* | @*) ;;
		/*) install_name_tool -change "$dep" "@rpath/${dep##*/}" "$f" ;;
		esac
	done < <(deps_of "$f")
	codesign --force -s - "$f"
done
