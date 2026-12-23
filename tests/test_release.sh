#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin" "$work/dist"
printf '1.2.3\n' > "$work/VERSION"
for name in \
    hspf90-1.2.3-Linux-x86_64.deb \
    hspf90-1.2.3-Linux-x86_64.rpm \
    hspf90-1.2.3-macOS-arm64.zip \
    hspf90-1.2.3-Windows-x86_64.zip \
    hspf90-1.2.3-Windows-x86_64.exe; do
    printf 'package\n' > "$work/dist/$name"
done

cat > "$work/bin/git" <<'EOF'
#!/usr/bin/env bash
set -eu
echo "git $*" >> "$CALLS"
case "$1" in
    rev-parse)
        if [[ $2 == HEAD ]]; then echo commit; else echo "$TAG_SHA"; fi
        ;;
    ls-remote) exit "$TAG_STATUS" ;;
    fetch|push) ;;
    *) exit 1 ;;
esac
EOF
cat > "$work/bin/gh" <<'EOF'
#!/usr/bin/env bash
set -eu
echo "gh $*" >> "$CALLS"
if [[ $1 == api && $2 == --include ]]; then
    if [[ $RELEASE_EXISTS == yes ]]; then
        echo 'HTTP/2.0 200 OK'
    else
        echo 'HTTP/2.0 404 Not Found'
        exit 1
    fi
elif [[ $1 == api && $2 == --paginate ]]; then
    printf '%s\n' "$EXISTING_ASSET"
elif [[ $1 == api ]]; then
    echo 123
elif [[ $1 != release ]]; then
    exit 1
fi
EOF
chmod +x "$work/bin/git" "$work/bin/gh"
export PATH="$work/bin:$PATH" CALLS="$work/calls" GITHUB_REPOSITORY=example/hspf90
export TAG_SHA=commit TAG_STATUS=0 RELEASE_EXISTS=yes EXISTING_ASSET=
cd "$work"

export TAG_STATUS=2 RELEASE_EXISTS=no
bash "$root/.github/scripts/publish-release.sh" --check-only
if grep -Eq '^gh release (create|upload)|^git push' "$CALLS"; then
    echo "Preflight changed the release" >&2
    exit 1
fi

: > "$CALLS"
export TAG_STATUS=0 RELEASE_EXISTS=yes
export TAG_SHA=other
if bash "$root/.github/scripts/publish-release.sh"; then
    echo "Expected a mismatched tag to fail" >&2
    exit 1
fi
if grep -Eq '^gh release (create|upload)|^git push' "$CALLS"; then
    echo "Mismatched tag changed the release" >&2
    exit 1
fi

: > "$CALLS"
export TAG_SHA=commit EXISTING_ASSET=hspf90-1.2.3-Windows-x86_64.zip
bash "$root/.github/scripts/publish-release.sh"
[[ $(grep -c '^gh release upload ' "$CALLS") == 4 ]]
if grep '^gh release upload ' "$CALLS" | grep -Fq "$EXISTING_ASSET"; then
    echo "Existing asset was uploaded again" >&2
    exit 1
fi

: > "$CALLS"
export TAG_STATUS=2 RELEASE_EXISTS=no EXISTING_ASSET=
bash "$root/.github/scripts/publish-release.sh"
grep -q '^git push ' "$CALLS"
grep -q '^gh release create ' "$CALLS"
[[ $(grep -c '^gh release upload ' "$CALLS") == 5 ]]

: > "$CALLS"
export RELEASE_EXISTS=yes
if bash "$root/.github/scripts/publish-release.sh"; then
    echo "Expected a release with a missing tag to fail" >&2
    exit 1
fi
if grep -Eq '^gh release (create|upload)|^git push' "$CALLS"; then
    echo "Release with a missing tag was changed" >&2
    exit 1
fi

: > "$CALLS"
export TAG_STATUS=1 RELEASE_EXISTS=no
if bash "$root/.github/scripts/publish-release.sh"; then
    echo "Expected a remote tag lookup error to fail" >&2
    exit 1
fi
if grep -Eq '^gh release (create|upload)|^git push' "$CALLS"; then
    echo "Remote lookup error changed the release" >&2
    exit 1
fi

: > "$CALLS"
rm dist/hspf90-1.2.3-Linux-x86_64.rpm
if bash "$root/.github/scripts/publish-release.sh"; then
    echo "Expected a missing package to fail" >&2
    exit 1
fi
if grep -Eq '^gh |^git (push|fetch|ls-remote)' "$CALLS"; then
    echo "Missing package triggered a remote operation" >&2
    exit 1
fi
