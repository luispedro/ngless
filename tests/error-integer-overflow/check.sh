#!/usr/bin/env bash
if ! grep -q 'Integer overflow: 9223372036854775807 + 1 does not fit in a 64-bit integer' output.stderr.txt; then
    echo "check failed: expected integer overflow error not found on stderr"
    exit 1
fi
exit 0
