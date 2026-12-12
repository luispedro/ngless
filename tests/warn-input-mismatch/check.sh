#!/usr/bin/env bash
# The script runs to completion, but warns about each of the problems in its inputs.
fail() { echo "check failed: $*"; exit 1; }

grep -q "The paired-end FastQ files 'mate1.fq' and 'mate2.fq' do not seem to be paired: read @r2/1 is paired with read @x2/2" output.stderr.txt \
    || fail "expected mismatched-mates warning not found on stderr"
grep -q "no line of the GFF file 'genes.gff' has feature type 'CDS'" output.stderr.txt \
    || fail "expected missing-feature warning not found on stderr"
grep -q "none of the 'gene' lines of the GFF file 'genes.gff' has the attribute 'Nme'.*Did you mean 'Name'" output.stderr.txt \
    || fail "expected missing-attribute warning not found on stderr"
