#!/usr/bin/env bash
set -euo pipefail

if [[ $# == 0 ]]; then
    check_only=false
elif [[ $# == 1 && $1 == --check-only ]]; then
    check_only=true
else
    echo "Usage: $0 [--check-only]" >&2
    exit 1
fi

version=$(tr -d '\r\n' < VERSION)
if [[ ! $version =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
    echo "Invalid VERSION: $version" >&2
    exit 1
fi
tag="v$version"
sha=$(git rev-parse HEAD)

if [[ $check_only == false ]]; then
    for name in \
        "hspf90-${version}-Linux-x86_64.deb" \
        "hspf90-${version}-Linux-x86_64.rpm" \
        "hspf90-${version}-macOS-arm64.zip" \
        "hspf90-${version}-Windows-x86_64.zip" \
        "hspf90-${version}-Windows-x86_64.exe"; do
        if [[ ! -s "dist/$name" ]]; then
            echo "Missing or empty release package: $name" >&2
            exit 1
        fi
    done
fi

response=$(mktemp)
trap 'rm -f "$response" "$response.err"' EXIT
if gh api --include "repos/$GITHUB_REPOSITORY/releases/tags/$tag" > "$response" 2> "$response.err"; then
    release_exists=true
elif grep -Eq '^HTTP/[^ ]+ 404([[:space:]]|$)' "$response"; then
    release_exists=false
else
    echo "Could not check release $tag:" >&2
    cat "$response" >&2
    cat "$response.err" >&2
    exit 1
fi

set +e
git ls-remote --exit-code --refs origin "refs/tags/$tag" > /dev/null
status=$?
set -e
if [[ $status == 0 ]]; then
    git fetch --no-tags origin "refs/tags/$tag"
    tagged_sha=$(git rev-parse 'FETCH_HEAD^{commit}')
    if [[ $tagged_sha != "$sha" ]]; then
        echo "$tag points to $tagged_sha, not $sha; bump VERSION." >&2
        exit 1
    fi
elif [[ $status == 2 ]]; then
    if [[ $release_exists == true ]]; then
        echo "Release $tag exists but its tag is missing; refusing to recreate it." >&2
        exit 1
    fi
    if [[ $check_only == false ]]; then
        git push origin "$sha:refs/tags/$tag"
    fi
else
    echo "Could not check whether $tag exists." >&2
    exit "$status"
fi

if [[ $check_only == true ]]; then
    exit 0
fi

if [[ $release_exists == false ]]; then
    gh release create "$tag" --verify-tag --generate-notes
fi

release_id=$(gh api "repos/$GITHUB_REPOSITORY/releases/tags/$tag" --jq '.id')
existing=$(gh api --paginate "repos/$GITHUB_REPOSITORY/releases/$release_id/assets?per_page=100" --jq '.[].name')
for name in \
    "hspf90-${version}-Linux-x86_64.deb" \
    "hspf90-${version}-Linux-x86_64.rpm" \
    "hspf90-${version}-macOS-arm64.zip" \
    "hspf90-${version}-Windows-x86_64.zip" \
    "hspf90-${version}-Windows-x86_64.exe"; do
    if grep -Fqx -- "$name" <<< "$existing"; then
        echo "Keeping existing asset: $name"
    else
        gh release upload "$tag" "dist/$name"
    fi
done
