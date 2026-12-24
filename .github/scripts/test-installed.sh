#!/usr/bin/env bash
set -euo pipefail

prefix=$1
root=$PWD
if command -v python > /dev/null; then
    python=python
elif command -v python3 > /dev/null; then
    python=python3
else
    echo "Python is required to compare installed-program output" >&2
    exit 1
fi
for data in message.wdm hspfmsg.wdm; do
    test -s "$prefix/share/hspf90/$data"
done
for program in hspf90 wdimex wdmrx; do
    if [[ ${RUNNER_OS:-} == Windows ]]; then
        test -f "$prefix/bin/$program.exe"
    else
        test -x "$prefix/bin/$program"
    fi
done

if [[ ${RUNNER_OS:-} == macOS ]]; then
    if [[ -d $prefix/bin/Frameworks ]]; then
        find "$prefix/bin/Frameworks" \
            \( -type f -name '*.dylib' -o -type d -name '*.framework' \) -print0 |
            while IFS= read -r -d '' embedded; do
                codesign --verify --strict "$embedded"
            done
    fi
    for library in "$prefix"/lib/*.dylib; do
        if [[ -f $library && ! -L $library ]]; then
            codesign --verify --strict "$library"
        fi
    done
    for binary in "$prefix"/bin/*; do
        if [[ -f $binary && ! -L $binary ]]; then
            codesign --verify --strict "$binary"
            dependencies=$(otool -L "$binary")
            while IFS= read -r line; do
                if [[ $line =~ ^[[:space:]]+(/[^[:space:]]+) ]]; then
                    case "${BASH_REMATCH[1]}" in
                        /usr/lib/*|/System/Library/*) ;;
                        *)
                            echo "Non-system absolute dependency in $binary: $line" >&2
                            exit 1
                            ;;
                    esac
                fi
            done <<< "$dependencies"
        fi
    done
fi

executable="$prefix/bin/hspf90"
if [[ ${RUNNER_OS:-} == Windows ]]; then
    executable="$executable.exe"
    runtime_path="$prefix/bin:/c/Windows/System32:/c/Windows"
else
    runtime_path="$prefix/bin:/usr/bin:/bin"
fi
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
run=0
for invocation in "$executable" hspf90; do
    ((run+=1))
    mkdir "$work/run"
    cp tests/TEST01.UCI tests/TEST01.WDM tests/TEST01DT.P91 "$work/run/"
    if ! (
        cd "$work/run"
        env -u LD_LIBRARY_PATH -u DYLD_LIBRARY_PATH -u CONDA_PREFIX -u HSPF_PATH_PREFIX \
            PATH="$runtime_path" "$invocation" TEST01.UCI > output.log 2>&1
    ); then
        cat "$work/run/output.log" >&2
        echo "Installed HSPF execution failed: $invocation" >&2
        exit 1
    fi
    if ! grep -F 'HSPF message file found:' "$work/run/output.log" | \
        grep -Fq '../share/hspf90/hspfmsg.wdm'; then
        cat "$work/run/output.log" >&2
        echo "Installed HSPF message file was not found" >&2
        exit 1
    fi
    "$python" "$root/tests/compare_ech.py" "$work/run/test01.ech" "$root/tests/reference/test01.ech"
    mv "$work/run" "$work/run-$run"
done
