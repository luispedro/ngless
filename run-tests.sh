#!/usr/bin/env bash

shopt -s nullglob

# This script is located on the root of the repository:
basedir="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"

# Which ngless binary to test. Defaults to `ngless` on the PATH (which may be an
# installed release, not your build); to test a local build, use e.g.
# NGLESS_BIN=target/release/ngless ./run-tests.sh
NGLESS_BIN="${NGLESS_BIN:-ngless}"

# Resolve to an absolute path so it keeps working after we `cd` into each test
# directory (e.g. when check.sh scripts invoke it), and export it so those
# scripts can find the same binary that is being tested.
if [[ "$NGLESS_BIN" == */* ]]; then
    NGLESS_BIN="$( cd "$( dirname "$NGLESS_BIN" )" && pwd )/$( basename "$NGLESS_BIN" )"
fi
export NGLESS_BIN

# Check that ngless is correctly installed:
if ! "$NGLESS_BIN" --check-install ; then
    echo "$NGLESS_BIN --check-install failed."
    exit 1
fi

TEST_PREFIX="$1"

echo ">>> Running tests with: $("$NGLESS_BIN" --version-debug) <<<"

ok="yes"
failed_tests=""
for testdir in tests/*; do
    if test -d "$testdir"; then
        # Run only tests with specified PREFIX
        # Useful to run only 'long-' tests or 'regression'
        if [[ "x$TEST_PREFIX" != "x" ]] && [[ "$testdir" != tests/${TEST_PREFIX}* ]]; then
            continue
        fi
        cur_ok=yes
        echo "Running $testdir"
        cd "$testdir"
        mkdir -p temp
        validate_arg=""
        if [[ $testdir == tests/error-validation-* ]] ; then
            validate_arg="-n"
        fi
        if test -x run.sh; then
            NGLESS_BIN=$NGLESS_BIN ./run.sh >output.stdout.txt 2>output.stderr.txt
            ngless_exit=$?
        else
            cmd_args=""
            if test -f cmdargs ; then
                cmd_args="$(cat cmdargs)"
            fi
            "$NGLESS_BIN" --quiet -t temp $cmd_args $validate_arg *.ngl > output.stdout.txt 2>output.stderr.txt
            ngless_exit=$?
        fi
        if [[ $testdir == tests/error-* ]] ; then
            if test $ngless_exit -eq "0"; then
                echo "NGLess exited with exit code 0, even though an error was expected in test"
                cur_ok=no
            fi
        else
            if test $ngless_exit -ne "0"; then
                echo "Error non-zero exit in test: $testdir"
                cur_ok=no
            fi
        fi
        for f in expected.*; do
            out=output${f#expected}
            diff -u "$f" "$out"
            if test $? -ne "0"; then
               echo "ERROR in test $testdir: $out did not match $f"
               cur_ok=no
            fi
        done
        if test -x ./check.sh; then
            ./check.sh
            if test $? -ne "0"; then
                echo "ERROR in test $testdir: ./check.sh failed"
                cur_ok=no
            fi
        fi

        if test $cur_ok = "no"; then
            echo "ERROR: Output from from ngless was:"
            cat output.stdout.txt
            cat output.stderr.txt
            ok=no
            failed_tests="${failed_tests} ${testdir}"
        fi

        if test -x ./cleanup.sh; then
            ./cleanup.sh
        fi
        rm -rf temp
        rm -rf ./*.output_ngless
        rm -f output.*
        cd "$basedir"
    fi
done

if test $ok = "yes"; then
    echo "All done."
else
    echo "The following tests failed:"
    for f in $failed_tests; do
        echo " - $f"
    done
    exit 1
fi
