#!/usr/bin/env bash
fail() { echo "check failed: $*"; exit 1; }

if grep -q "panicked" output.stderr.txt; then
    fail "ngless panicked"
fi
grep -q "Paired-end FastQ files have a different number of reads: 'mate1.fq' has more reads than its mate 'mate2.fq'" output.stderr.txt \
    || fail "expected unequal-mates error message not found on stderr"

# Generate FASTQ with records numbered $2..$3 into $1
gen() {
    for i in $(seq "$2" "$3"); do
        printf '@r%d\nACGTACGTACGTACGTACGT\n+\nIIIIIIIIIIIIIIIIIIII\n' "$i"
    done > "$1"
}
tdir=$(mktemp -d)
trap 'rm -rf "$tdir"' EXIT
run() {
    printf "ngless '1.6'\ninput = paired('%s', '%s')\ninput = preprocess(input) using |read|:\n    read = substrim(read, min_quality=20)\nwrite(input, ofile='%s/out.fq')\n" \
        "$1" "$2" "$tdir" > "$tdir/script.ngl"
    shift 2
    "$NGLESS_BIN" --quiet -t "$tdir" "$@" "$tdir/script.ngl" > "$tdir/stdout" 2> "$tdir/stderr"
}

# Mate 2 longer, the extra read is past the first block (4096 reads), with multiple threads
gen "$tdir/a.fq" 1 4096
gen "$tdir/b.fq" 1 4097
run "$tdir/a.fq" "$tdir/b.fq" -j 4 && fail "unequal mates (mate 2 longer) did not fail"
grep -q "'$tdir/b.fq' has more reads than its mate '$tdir/a.fq'" "$tdir/stderr" \
    || fail "expected unequal-mates error (mate 2 longer) not found: $(cat "$tdir/stderr")"

# Equal files across a block boundary still work
gen "$tdir/b.fq" 1 4096
run "$tdir/a.fq" "$tdir/b.fq" || fail "equal mates failed: $(cat "$tdir/stderr")"

# A truncated trailing record is reported as malformed input
gen "$tdir/b.fq" 1 4096
printf '@r4097\nACGT\n' >> "$tdir/b.fq"
run "$tdir/a.fq" "$tdir/b.fq" && fail "truncated mate did not fail"
grep -q "panicked" "$tdir/stderr" && fail "ngless panicked on truncated mate"
grep -qi "multiple of 4" "$tdir/stderr" \
    || fail "expected truncated-record error not found: $(cat "$tdir/stderr")"
exit 0
