#!/usr/bin/env bash
if grep -q "panicked" output.stderr.txt; then
    echo "check failed: ngless panicked"
    exit 1
fi
if ! grep -q 'Malformed FastQ record "@r2": quality character' output.stderr.txt; then
    echo "check failed: expected bad-quality error message not found on stderr"
    exit 1
fi
exit 0
