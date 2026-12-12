#!/usr/bin/env bash
# External-module citations must also be recorded in the run report (deduplicated).
set -e
grep -q 'Unique-Citation-Marker-F15' cited.ngl.output_ngless/citations.txt
grep -q 'Unique-Citation-Marker-F15' cited.ngl.output_ngless/index.html
test "$(grep -c 'NG-meta-profiler' cited.ngl.output_ngless/citations.txt)" -eq 1
