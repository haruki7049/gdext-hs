#!/usr/bin/env bash
# Usage: fetch URL SHA256 FILE
# Downloads URL to FILE, and fails unless it has the given SHA-256.
set -euo pipefail

curl -fsSL -o "$3" "$1"
echo "$2  $3" | sha256sum -c
