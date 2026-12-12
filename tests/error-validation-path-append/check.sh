#!/usr/bin/env bash
# Must be reported as an ordinary script error, not as an internal error.
if grep -q "Should Not Occur\|github.com/ngless-toolkit/ngless/issues" output.stderr.txt; then
    echo "check failed: a bad user script was reported as an internal ngless bug"
    exit 1
fi
if ! grep -q "line 5): Operator </> must be applied to a pair of strings (got Integer and Integer)" output.stderr.txt; then
    echo "check failed: expected error message not found on stderr"
    exit 1
fi
exit 0
