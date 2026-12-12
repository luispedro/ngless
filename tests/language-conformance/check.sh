#!/usr/bin/env bash
set -e
if ! grep -q "^escape:a"$'\r'"b"$'\t'"c\\\\d$" output.stdout.txt; then
    echo "check failed: string escapes (\\r, \\t, \\\\) not handled as documented"
    exit 1
fi
if grep -q "wrong:" output.stdout.txt || ! grep -q "^nested: ok$" output.stdout.txt; then
    echo "check failed: nested if/else bound incorrectly"
    exit 1
fi
if ! grep -q "^conditional: ok$" output.stdout.txt; then
    echo "check failed: conditionally assigned variable"
    exit 1
fi
if ! grep -q "Line 29\]: Variable \`y\` may be used before it is assigned" output.stderr.txt; then
    echo "check failed: missing warning for a possibly unassigned variable"
    exit 1
fi
