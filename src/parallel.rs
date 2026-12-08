//! In-process parallelism for NGLess's own compute (preprocess, count, select, ...).
//!
//! Two things live here:
//!
//!  * A **global thread configuration** set once from the command line (`--jobs`/`--threads`
//!    and `--strict-threads`), mirroring how Haskell drives everything off GHC's
//!    `numCapabilities` (set once via `setNumCapabilities`). The default is a single thread,
//!    matching the Haskell default (`NThreads 1`) and keeping output byte-for-byte
//!    reproducible unless the user opts in.
//!
//!  * [`par_for_each_ordered`], an **order-preserving** parallel map over a pool of persistent
//!    workers — the Rust analogue of conduit's `asyncMapEitherC`. Results are handed back in
//!    input order regardless of which worker finishes first, so every consumer that feeds it an
//!    ordered stream keeps producing byte-identical output at any thread count.

use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

/// Worker count for NGLess's own parallel work (`>= 1`). Defaults to a single thread (the Haskell
/// default) so callers reached before [`init`] — e.g. unit tests — behave deterministically.
static N_THREADS: AtomicUsize = AtomicUsize::new(1);
/// `--strict-threads`: reserve one core for NGLess/system work when handing a thread count to
/// external tools (mirrors `nConfStrictThreads`).
static STRICT: AtomicBool = AtomicBool::new(false);

/// Initialise the global thread configuration from the parsed command line. Called once at
/// startup (mirrors building the single global `nglConfiguration`).
pub fn init(n_threads: usize, strict: bool) {
    N_THREADS.store(n_threads.max(1), Ordering::Relaxed);
    STRICT.store(strict, Ordering::Relaxed);
}

/// Number of worker threads to use for NGLess's own in-process parallel work.
pub fn n_threads() -> usize {
    N_THREADS.load(Ordering::Relaxed)
}

/// Override the worker thread count after [`init`]. Used by the `batch` standard module, which on
/// load supersedes the command-line `--jobs` value with the batch scheduler's CPU allotment
/// (mirrors the `setNumCapabilities` call in `StandardModules/Batch.hs`). `strict` is left as set
/// by [`init`]. Like `init`, this must run before any parallel work begins.
pub fn override_n_threads(n_threads: usize) {
    N_THREADS.store(n_threads.max(1), Ordering::Relaxed);
}

/// Thread count to pass to an external tool (`bwa`/`minimap2`/`samtools`). With `--strict-threads`
/// and more than one core, reserve one core for NGLess/system work (mirrors `bwathreads` in
/// `Bwa.hs` and `samtoolsthreads` in `Utils/Samtools.hs`); otherwise hand the tool the full count.
pub fn external_tool_threads() -> usize {
    let n = n_threads();
    if STRICT.load(Ordering::Relaxed) && n > 1 {
        n - 1
    } else {
        n
    }
}

/// Apply `f` to each item of `items` on a pool of `n_threads` persistent workers, handing every
/// result to `sink` **in input order**; stops at (and returns) the first `Err` from `sink`.
///
/// This is a pipeline (rather than waves of `n_threads` items separated by barriers): the calling
/// thread keeps pulling items from `items` (so the source must be cheap — e.g. cutting raw records
/// into blocks — with the expensive work done in `f`) while the workers are busy, and results are
/// reordered through a small buffer. At most `2 * n_threads` items are in flight at any time,
/// which bounds memory. Workers are spawned once per call, and a slow item only delays the output
/// of later items instead of idling every other worker.
///
/// With `n_threads == 1` it degrades to a plain serial loop on the calling thread. A panic in
/// `f` is propagated to the caller.
pub fn par_for_each_ordered<T, R, E, I, F, S>(
    items: I,
    n_threads: usize,
    f: F,
    mut sink: S,
) -> Result<(), E>
where
    I: Iterator<Item = T>,
    F: Fn(T) -> R + Sync,
    S: FnMut(R) -> Result<(), E>,
    T: Send,
    R: Send,
{
    use std::sync::mpsc;
    use std::sync::Mutex;

    let n = n_threads.max(1);
    let mut items = items;
    if n == 1 {
        for t in items {
            sink(f(t))?;
        }
        return Ok(());
    }
    let max_in_flight = 2 * n;
    type Panic = Box<dyn std::any::Any + Send + 'static>;
    let (job_tx, job_rx) = mpsc::sync_channel::<(usize, T)>(max_in_flight);
    let job_rx = Mutex::new(job_rx);
    let (res_tx, res_rx) = mpsc::channel::<(usize, Result<R, Panic>)>();
    let (job_rx, f) = (&job_rx, &f);
    // `move`: the closure owns `job_tx`, which is thus dropped when it returns (normally or early
    // on a sink error), letting the workers drain and exit before the scope joins them.
    std::thread::scope(move |s| {
        for _ in 0..n {
            let res_tx = res_tx.clone();
            s.spawn(move || loop {
                // The lock is held only while waiting for the next job, and jobs are coarse
                // (blocks of thousands of records), so contention is negligible.
                let job = job_rx.lock().unwrap_or_else(|e| e.into_inner()).recv();
                let Ok((i, t)) = job else { break };
                let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| f(t)));
                if res_tx.send((i, r)).is_err() {
                    break;
                }
            });
        }
        drop(res_tx);

        let mut pending: std::collections::BTreeMap<usize, R> = std::collections::BTreeMap::new();
        let (mut next_in, mut next_out) = (0usize, 0usize);
        let mut source_done = false;
        loop {
            while !source_done && next_in - next_out < max_in_flight {
                match items.next() {
                    Some(t) => {
                        job_tx
                            .send((next_in, t))
                            .expect("par_for_each_ordered: workers exited early");
                        next_in += 1;
                    }
                    None => source_done = true,
                }
            }
            if next_out == next_in {
                return Ok(());
            }
            let (i, r) = res_rx
                .recv()
                .expect("par_for_each_ordered: workers exited early");
            match r {
                Ok(r) => {
                    pending.insert(i, r);
                }
                Err(p) => {
                    drop(job_tx);
                    std::panic::resume_unwind(p);
                }
            }
            while let Some(r) = pending.remove(&next_out) {
                next_out += 1;
                sink(r)?;
            }
        }
    })
}

/// Group a fallible stream into fixed-size blocks, the natural work unit for [`par_for_each_ordered`]
/// (a single read is too small to amortise hand-off cost; a block of a few thousand is not).
///
/// Each yielded item is `Ok(Vec<_>)` of up to `size` elements, or the first `Err` encountered —
/// at which point iteration is meant to stop (the caller short-circuits, and on error the run is
/// abandoned, so the partially gathered block is irrelevant).
pub fn chunked<I, X, E>(mut it: I, size: usize) -> impl Iterator<Item = Result<Vec<X>, E>>
where
    I: Iterator<Item = Result<X, E>>,
{
    let size = size.max(1);
    let mut done = false;
    std::iter::from_fn(move || {
        if done {
            return None;
        }
        let mut buf = Vec::with_capacity(size);
        for _ in 0..size {
            match it.next() {
                Some(Ok(x)) => buf.push(x),
                Some(Err(e)) => {
                    // Fuse: once an error is seen, stop — the run is being abandoned and any
                    // records gathered before it in this block are irrelevant.
                    done = true;
                    return Some(Err(e));
                }
                None => {
                    done = true;
                    break;
                }
            }
        }
        if buf.is_empty() {
            None
        } else {
            Some(Ok(buf))
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn chunked_groups_and_stops_on_error() {
        let ok: Vec<Result<i32, ()>> = (0..10).map(Ok).collect();
        let blocks: Vec<Result<Vec<i32>, ()>> = chunked(ok.into_iter(), 4).collect();
        assert_eq!(
            blocks,
            vec![Ok(vec![0, 1, 2, 3]), Ok(vec![4, 5, 6, 7]), Ok(vec![8, 9])]
        );
        // An error terminates the stream at the block where it occurs.
        let withbad: Vec<Result<i32, &str>> =
            vec![Ok(0), Ok(1), Err("boom"), Ok(3)].into_iter().collect();
        let blocks: Vec<Result<Vec<i32>, &str>> = chunked(withbad.into_iter(), 4).collect();
        assert_eq!(blocks, vec![Err("boom")]);
    }

    #[test]
    fn for_each_ordered_matches_serial() {
        let serial: Vec<u64> = (0..1000u64).map(|x| x * x).collect();
        for n in [1usize, 2, 3, 8, 16] {
            let mut got = Vec::new();
            let r: Result<(), ()> = par_for_each_ordered(
                0..1000u64,
                n,
                |x| x * x,
                |y| {
                    got.push(y);
                    Ok(())
                },
            );
            assert!(r.is_ok());
            assert_eq!(got, serial, "mismatch at n_threads={n}");
        }
    }

    #[test]
    fn for_each_ordered_uneven_work_keeps_order() {
        // Early items are the slowest, so later ones finish first and must be held back.
        let mut got = Vec::new();
        let r: Result<(), ()> = par_for_each_ordered(
            0..64u64,
            8,
            |x| {
                std::thread::sleep(std::time::Duration::from_millis(64 - x));
                x
            },
            |y| {
                got.push(y);
                Ok(())
            },
        );
        assert!(r.is_ok());
        assert_eq!(got, (0..64).collect::<Vec<_>>());
    }

    #[test]
    fn for_each_ordered_stops_at_first_sink_error() {
        for n in [1usize, 4] {
            let mut seen = Vec::new();
            let r = par_for_each_ordered(
                0..1_000_000u64,
                n,
                |x| x,
                |y| {
                    if y == 10 {
                        return Err(y);
                    }
                    seen.push(y);
                    Ok(())
                },
            );
            assert_eq!(r, Err(10));
            assert_eq!(seen, (0..10).collect::<Vec<_>>());
        }
    }

    #[test]
    #[should_panic(expected = "boom")]
    fn for_each_ordered_propagates_worker_panic() {
        let _: Result<(), ()> = par_for_each_ordered(
            0..100u64,
            4,
            |x| {
                if x == 37 {
                    panic!("boom");
                }
                x
            },
            |_| Ok(()),
        );
    }

    #[test]
    fn for_each_ordered_handles_empty_and_short_input() {
        for n in [1usize, 8] {
            let mut got: Vec<u64> = Vec::new();
            let r: Result<(), ()> = par_for_each_ordered(
                std::iter::empty::<u64>(),
                n,
                |x| x,
                |y| {
                    got.push(y);
                    Ok(())
                },
            );
            assert!(r.is_ok() && got.is_empty());
            // Fewer items than threads.
            let r: Result<(), ()> = par_for_each_ordered(
                vec![10u64, 20, 30].into_iter(),
                n,
                |x| x + 1,
                |y| {
                    got.push(y);
                    Ok(())
                },
            );
            assert!(r.is_ok());
            assert_eq!(got, vec![11, 21, 31]);
        }
    }
}
