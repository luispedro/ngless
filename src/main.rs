use std::process::exit;

// glibc's malloc serialises on per-arena locks when memory allocated on one thread is freed on
// another (reads are parsed on the reader thread and dropped on the worker threads), which turned
// parallel preprocess into a futex storm. mimalloc's thread-local free lists avoid that.
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() {
    let code = ngless::run(std::env::args().skip(1));
    exit(code);
}
