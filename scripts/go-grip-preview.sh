#!/usr/bin/env bash
# Build the pinned renderer in the mounted Emacs directory and reuse it.
set -euo pipefail

emacs_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)
module=github.com/chrishrb/go-grip
version=v0.10.0
source_patch="$emacs_dir/patches/go-grip-0.10.0-preview-assets.patch"
cache_dir="$emacs_dir/.cache/go-grip-preview"
fingerprint=$(cat -- "${BASH_SOURCE[0]}" "$source_patch" | sha256sum)
binary="$cache_dir/go-grip-$version-$(uname -m)-${fingerprint%% *}"

if [[ ! -x "$binary" ]]; then
  mkdir -p -- "$cache_dir"
  build_dir=$(mktemp -d "$cache_dir/.build.XXXXXX")
  trap 'rm -rf -- "$build_dir"' EXIT
  export GOWORK=off CGO_ENABLED=0
  (
    cd -- "$build_dir"
    go mod download "$module@$version"
    cp -R -- "$(go env GOMODCACHE)/$module@$version/." source
    chmod -R u+w source
    cd source
    patch --batch --forward --silent -p1 < "$source_patch"
    go build -mod=readonly -trimpath -o ../go-grip .
  )
  mv -f -- "$build_dir/go-grip" "$binary"
fi

if [[ ${1:-} == --prepare ]]; then
  printf '%s\n' "$binary"
else
  exec "$binary" "$@"
fi
