#!/usr/bin/env bash

grep -q "cannot be told apart" output.stderr.txt || exit 1
# The error is raised before any lock is claimed
[ -e ngless-locks ] && exit 1
exit 0
