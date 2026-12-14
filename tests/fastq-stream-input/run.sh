#!/usr/bin/env bash
# FASTQ input from streams that can only be read once: a pipe on standard input and process
# substitutions (/dev/fd/N)
set -e
cat mate1.fq | "$NGLESS_BIN" --quiet -t temp stdin.ngl
"$NGLESS_BIN" --quiet -t temp fds.ngl 3< <(cat mate1.fq) 4< <(cat mate2.fq)
