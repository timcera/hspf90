#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

prefix="$work/root/opt/HSPF 90"
frameworks="$prefix/bin/Frameworks"
outer="$frameworks/Foo.framework"
inner="$outer/Versions/A/Frameworks/Inner.framework"
inner_library="$inner/Versions/A/libinner.dylib"
mkdir -p "$work/tools" "$prefix/lib" "$inner/Versions/A"
touch "$prefix/bin/hspf90" "$prefix/bin/wdimex" "$prefix/bin/wdmrx" \
    "$prefix/lib/libhspf90.dylib" "$frameworks/libcompiler.dylib" \
    "$outer/Versions/A/libhelper.dylib" "$inner_library"
ln -s libcompiler.dylib "$frameworks/libalias.dylib"
ln -s Foo.framework "$frameworks/Alias.framework"
ln -s A "$outer/Versions/Current"
ln -s libhspf90.dylib "$prefix/lib/libalias.dylib"

cat > "$work/tools/codesign" <<'EOF'
#!/usr/bin/env bash
set -eu
case "$1" in
    --force)
        [[ $# == 4 && $2 == --sign && $3 == - ]]
        item=$4
        ;;
    --verify)
        [[ $# == 3 && $2 == --strict ]]
        item=$3
        ;;
    *) exit 1 ;;
esac
if [[ ${FAIL_ITEM:-} == "$item" ]]; then
    exit 23
fi
printf '%s\n' "$item" >> "$SIGN_LOG"
EOF
chmod +x "$work/tools/codesign"
export PATH="$work/tools:$PATH" SIGN_LOG="$work/sign.log" DESTDIR="$work/root"

cmake "-DCMAKE_INSTALL_PREFIX=/opt/HSPF 90" -P "$root/cmake/Modules/SignMacOSBundle.cmake"
expected=(
    "$inner_library" "$inner" "$outer/Versions/A/libhelper.dylib" "$outer"
    "$frameworks/libcompiler.dylib" "$prefix/lib/libhspf90.dylib"
    "$prefix/bin/hspf90" "$prefix/bin/wdimex" "$prefix/bin/wdmrx"
)
[[ $(wc -l < "$SIGN_LOG") -eq ${#expected[@]} ]]
for item in "${expected[@]}"; do
    grep -Fxq -- "$item" "$SIGN_LOG"
done
line_number() {
    grep -Fnx -- "$1" "$SIGN_LOG" | cut -d: -f1
}
[[ $(line_number "$inner_library") -lt $(line_number "$inner") ]]
[[ $(line_number "$inner") -lt $(line_number "$outer") ]]
[[ $(line_number "$outer/Versions/A/libhelper.dylib") -lt $(line_number "$outer") ]]
[[ $(line_number "$outer") -lt $(line_number "$prefix/bin/hspf90") ]]
[[ $(line_number "$prefix/lib/libhspf90.dylib") -lt $(line_number "$prefix/bin/hspf90") ]]

: > "$SIGN_LOG"
export FAIL_ITEM="$inner_library"
if cmake "-DCMAKE_INSTALL_PREFIX=/opt/HSPF 90" -P "$root/cmake/Modules/SignMacOSBundle.cmake" \
    > "$work/error.log" 2>&1; then
    echo "Expected a signing failure" >&2
    exit 1
fi
grep -Fq "Could not ad-hoc sign" "$work/error.log"
if grep -Fxq -- "$outer" "$SIGN_LOG"; then
    echo "Signed a containing framework after a nested signing failure" >&2
    exit 1
fi

unset FAIL_ITEM
: > "$SIGN_LOG"
export DESTDIR="$work/empty"
mkdir -p "$DESTDIR/opt/hspf/bin"
touch "$DESTDIR/opt/hspf/bin/hspf90"
cmake -DCMAKE_INSTALL_PREFIX=/opt/hspf -P "$root/cmake/Modules/SignMacOSBundle.cmake"
[[ $(wc -l < "$SIGN_LOG") -eq 1 ]]
grep -Fxq -- "$DESTDIR/opt/hspf/bin/hspf90" "$SIGN_LOG"

cat > "$prefix/bin/hspf90" <<'EOF'
#!/bin/sh
echo run >> "$RUN_LOG"
echo 'HSPF message file found: ../share/hspf90/hspfmsg.wdm'
EOF
cat > "$work/tools/otool" <<'EOF'
#!/usr/bin/env bash
set -eu
[[ $# == 2 && $1 == -L ]]
printf '%s:\n' "$2"
EOF
cat > "$work/tools/python" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
chmod +x "$prefix/bin/hspf90" "$prefix/bin/wdimex" "$prefix/bin/wdmrx" \
    "$work/tools/otool" "$work/tools/python"
mkdir -p "$prefix/share/hspf90"
printf 'data\n' > "$prefix/share/hspf90/message.wdm"
printf 'data\n' > "$prefix/share/hspf90/hspfmsg.wdm"
export RUN_LOG="$work/run.log"
: > "$SIGN_LOG"
(cd "$root" && RUNNER_OS=macOS bash .github/scripts/test-installed.sh "$prefix")
[[ $(wc -l < "$SIGN_LOG") -eq ${#expected[@]} ]]
for item in "${expected[@]}"; do
    grep -Fxq -- "$item" "$SIGN_LOG"
done
[[ $(wc -l < "$RUN_LOG") -eq 2 ]]

: > "$RUN_LOG"
export FAIL_ITEM="$inner_library"
if (cd "$root" && RUNNER_OS=macOS bash .github/scripts/test-installed.sh "$prefix") \
    > "$work/verify-error.log" 2>&1; then
    echo "Expected an embedded signature verification failure" >&2
    exit 1
fi
[[ ! -s $RUN_LOG ]]
