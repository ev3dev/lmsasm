#!/bin/bash
#
# Builds the release archives.
#
# Usage: build-releases.sh <version> <output-dir>

set -euo pipefail

version=$1
mkdir -p "$2"
output_dir=$(cd "$2" && pwd)

cd "$(dirname "$0")/.."

build_release() {
    local goos=$1
    local goarch=$2
    local name="lmsasm-$version-$goos-$goarch"
    local build_dir
    build_dir=$(mktemp -d)

    CGO_ENABLED=0 GOOS=$goos GOARCH=$goarch \
        go build -trimpath -o "$build_dir/" ./lmsasm ./lmsgen
    cp LICENSE.txt "$build_dir"
    (cd "$build_dir" && zip "$output_dir/$name.zip" ./*)
    rm -r "$build_dir"
}

build_release darwin amd64
build_release darwin arm64
build_release linux amd64
build_release linux arm64
build_release windows amd64
