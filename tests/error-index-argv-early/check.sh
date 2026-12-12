#!/usr/bin/env bash
# The ARGV index check (addIndexChecks) has no variable to wait for, so it floats to the top of the
# script: the run must abort before the first `println` ever executes.
if grep -q REACHED_MARKER output.stdout.txt; then
    echo "check failed: statements before the ARGV access ran; the ARGV check was not early"
    exit 1
fi
for pat in "Index access on line 7 is invalid" \
           "Index 2 is out of range for ARGV, which has 2 elements" \
           "ARGV = \['argv.ngl', 'first'\]" \
           "requires at least 2 command-line arguments, but 1 was given"; do
    if ! grep -q "$pat" output.stderr.txt; then
        echo "check failed: expected '$pat' on stderr"
        exit 1
    fi
done
exit 0
