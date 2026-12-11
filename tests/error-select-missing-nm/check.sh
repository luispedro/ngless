#!/usr/bin/env bash
if grep -q "panicked" output.stderr.txt; then
    echo "check failed: ngless panicked"
    exit 1
fi
if ! grep -q "Could not get NM tag for samline IWI-D00647" output.stderr.txt; then
    echo "check failed: expected missing-NM error message not found on stderr"
    exit 1
fi
exit 0
