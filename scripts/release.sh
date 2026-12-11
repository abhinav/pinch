#!/usr/bin/env bash
set -euo pipefail

if [[ $# -gt 0 && ( $# -ne 1 || $1 != --publish ) ]]; then
  printf 'Usage: %s [--publish]\n' "$0" >&2
  exit 2
fi

cd "$(dirname -- "$0")/.."

hpack
hpack pinch-core/package.yaml
cabal update
cabal test all

mkdir -p dist-newstyle/sdist
release_dir=$(mktemp -d dist-newstyle/sdist/release.XXXXXX)
cabal sdist pkg:pinch-core pkg:pinch --output-directory="$release_dir"

if [[ ${1-} == --publish ]]; then
  cabal upload --publish "$release_dir"/pinch-core-*.tar.gz
  cabal upload --publish "$release_dir"/pinch-[0-9]*.tar.gz
fi
