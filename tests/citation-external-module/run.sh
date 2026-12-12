#!/usr/bin/env bash
# Not `--quiet` (as the harness runs the other tests): quiet output has no header, and this test
# checks the citations listed in it.
exec "$NGLESS_BIN" -t temp cited.ngl
