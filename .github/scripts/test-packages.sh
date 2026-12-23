#!/usr/bin/env bash
set -euo pipefail

platform=$1
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
shopt -s nullglob

case "$platform" in
    Linux)
        debs=(dist/*.deb)
        rpms=(dist/*.rpm)
        [[ ${#debs[@]} == 1 && ${#rpms[@]} == 1 ]]
        mkdir "$work/deb" "$work/rpm"
        dpkg-deb -x "${debs[0]}" "$work/deb"
        (cd "$work/rpm" && rpm2cpio "$root/${rpms[0]}" | cpio -id --quiet)
        bash .github/scripts/test-installed.sh "$work/deb/usr"
        bash .github/scripts/test-installed.sh "$work/rpm/usr"
        ;;
    macOS|Windows)
        archives=(dist/*.zip)
        [[ ${#archives[@]} == 1 ]]
        (cd "$work" && cmake -E tar xf "$root/${archives[0]}")
        prefixes=("$work"/*)
        [[ ${#prefixes[@]} == 1 ]]
        bash .github/scripts/test-installed.sh "${prefixes[0]}"
        ;;
    *)
        echo "Unsupported platform: $platform" >&2
        exit 1
        ;;
esac
