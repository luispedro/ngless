GFF counting against CIGAR-aware reference positions, mate pairing and strandedness.

The expected outputs were checked against htseq-count 2.1.2 (all 18 tables agree),
which NGLess's count() modes follow:

    htseq-count -f sam -r name -s {no,yes,reverse} -t gene -i ID \
        -m {union,intersection-strict,intersection-nonempty} \
        --nonunique all -a 0 {single,paired}.sam features.gff

Cases (gene coordinates in features.gff; gC is two abutting intervals):
  s02  30S70M      soft clip takes no reference positions (gA only, not gB)
  s03  10M30D10M   deletion is a gap: only the second block reaches gD
  s04  30M         spans both intervals of gC: strict counts gC
  s05  10M200N10M  skipped region: blocks in gC and gD
  s06  50M100I50M  insertion takes no reference positions
  s07/s08          hard clip; =/X operations
  s09              SEQ='*' (placed by its CIGAR, not its sequence)
  s10              unmapped record placed at a gene: not counted
  s11  50M50S      soft clip must not reach gE
  p01..p06         mates evaluated together; the second mate counts on the
                   strand opposite to the one it aligns to
