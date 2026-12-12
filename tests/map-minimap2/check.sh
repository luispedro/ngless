#!/usr/bin/env bash
set -e

# Only the selected mapper is cited: minimap2, not BWA.
grep -q 'Minimap2: pairwise alignment' output.stdout.txt
! grep -q 'BWA-MEM' output.stdout.txt

exec diff <(grep -v '^@PG' output.sam) <(grep -v '^@PG' texpected.sam)
