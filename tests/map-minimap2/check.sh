#!/usr/bin/env bash
set -e

# Only the selected mapper is cited: minimap2, not BWA. (The tests run with --quiet, which hides the
# header on stdout, so check the citations recorded in the run report.)
citations=map-minimap2.ngl.output_ngless/citations.txt
grep -q 'Minimap2: pairwise alignment' "$citations"
! grep -q 'BWA-MEM' "$citations"

exec diff <(grep -v '^@PG' output.sam) <(grep -v '^@PG' texpected.sam)
