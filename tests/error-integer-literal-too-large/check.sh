#!/usr/bin/env bash
if ! grep -q "line 4, column 5): integer literal 9223372036854775808 is too large" output.stderr.txt; then
    echo "check failed: expected positioned literal error not found on stderr"
    exit 1
fi
if grep -q "panicked" output.stderr.txt; then
    echo "check failed: ngless panicked"
    exit 1
fi
exit 0
