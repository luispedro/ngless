#!/usr/bin/env bash
# Fuzz the ngless front end with cargo-fuzz (needs a nightly toolchain and `cargo install cargo-fuzz`).
#
#   fuzz/run.sh [TARGET] [SECONDS] [extra libFuzzer args...]
#
# TARGET is `parse` (tokenizer + parser only, fast) or `validate` (the whole `ngless -n` path,
# default). SECONDS defaults to 60; 0 runs until a crash or Ctrl+C. The corpus is seeded with the
# functional tests' scripts and kept in fuzz/corpus/TARGET (git-ignored); crashing inputs land in
# fuzz/artifacts/TARGET. Reproduce one with `cargo +nightly fuzz run TARGET <file>`.
set -euo pipefail

target="${1:-validate}"
seconds="${2:-60}"
shift $(( $# > 2 ? 2 : $# ))

cd "$(dirname "$0")"
corpus="corpus/$target"
mkdir -p "$corpus"
for f in ../tests/*/*.ngl; do
    name="seed-$(basename "$(dirname "$f")")-$(basename "$f")"
    if [ "$target" = validate ]; then
        # The first byte selects the mode (see fuzz_targets/validate.rs): seed both file mode
        # (\x01) and inline mode (\x00).
        printf '\001' | cat - "$f" > "$corpus/$name.file"
        printf '\000' | cat - "$f" > "$corpus/$name.inline"
    else
        cp "$f" "$corpus/$name"
    fi
done

# The validate target makes a sandbox (data directories, temporary files) under $TMPDIR in each
# fuzzing process: give it a scratch $TMPDIR, removed afterwards.
scratch="$(mktemp -d)"
trap 'rm -rf "$scratch"' EXIT
export TMPDIR="$scratch"

# -close_fd_mask=3 silences the error messages of the (expected) script failures.
cargo +nightly fuzz run "$target" "$corpus" -- \
    -dict=ngless.dict \
    -max_total_time="$seconds" \
    -timeout=10 \
    -close_fd_mask=3 \
    "$@"
