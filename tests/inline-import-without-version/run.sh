#!/usr/bin/env bash
# An inline script (-e) may import a module without declaring the version
# (a script file must still start with `ngless "1.7"`). Using minimap2 as the
# mapper requires the import.
exec "$NGLESS_BIN" --quiet -t temp -pe 'import "minimap2" version "1.7"
mapstats(map(fastq("reads.fq"), fafile="ref.fa", mapper="minimap2"))'
