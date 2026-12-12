//! Lock files for serialising expensive, cacheable side effects across concurrent NGLess
//! processes — chiefly reference downloads, FASTA splitting and mapper-index creation. This
//! mirrors `NGLess/Utils/LockFile.hs`.
//!
//! The model: a lock is a small file created **atomically** with `O_CREAT | O_EXCL`
//! (`create_new`), so exactly one process wins the race. The winner holds a [`LockGuard`]; when it
//! is dropped (normally or while unwinding) the lock file is removed. A loser consults
//! [`WhenExistsStrategy`]: do nothing, fail, or sleep-and-retry. A lock file older than `max_age`
//! is assumed stale (its owner died) and is reclaimed; with `mtime_update` the holder bumps the
//! file's mtime (a *heartbeat*) at an interval comfortably shorter than `max_age` (see
//! [`heartbeat_interval`]), so a healthy long-running job is never mistaken for stale.
//!
//! Plain files are used (rather than `flock`/`fcntl` locks) because the lock must work across the
//! hosts of a cluster on shared filesystems where advisory locks are unreliable. Stale reclamation
//! makes ownership subtle: a holder that is stalled for longer than `max_age` (suspended, swapping)
//! may have its lock reclaimed by another process. So every lock file carries a unique **ownership
//! token**, and every destructive operation is ownership-checked:
//!
//! - removing a lock (on release or on stale reclamation) first *renames* the file to a private
//!   name — an atomic operation that takes exactly one file — and only deletes it if it is still the
//!   file we meant to remove (our token on release; the same stale file on reclamation). Otherwise it
//!   is put back with `link`, which never overwrites. An old owner therefore never removes a
//!   replacement owner's lock.
//! - the heartbeat only refreshes a lock that still carries our token, and records the loss otherwise.
//! - [`LockGuard::verify`] lets a holder check (and refresh) its ownership immediately before an
//!   irreversible step, such as publishing a downloaded reference; it errors if the lock was lost.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::mpsc;
use std::sync::Arc;
use std::time::{Duration, Instant, SystemTime};

use crate::errors::{NgError, NgErrorType, NgResult};

/// Parameters for [`with_lock_file`]/[`acquire_lock`], mirroring Haskell's `LockParameters`.
pub struct LockParameters {
    /// The lock file to create.
    pub lock_fname: PathBuf,
    /// A lock file older than this is treated as stale and removed.
    pub max_age: Duration,
    /// What to do when the lock is already held by someone else.
    pub when_exists: WhenExistsStrategy,
    /// Spawn a background thread that refreshes the lock file's mtime (every
    /// [`heartbeat_interval`]`(max_age)`) so it is not mistaken for stale during a long-running
    /// critical section.
    pub mtime_update: bool,
}

/// What to do when the lock file already exists and is current, mirroring `WhenExistsStrategy`.
pub enum WhenExistsStrategy {
    /// Give up quietly: [`acquire_lock`] returns `Ok(None)`.
    IfLockedNothing,
    /// Fail with this error.
    IfLockedThrow(NgError),
    /// Sleep `time_between` and retry, up to `nr_retries` times.
    IfLockedRetry {
        nr_retries: u32,
        time_between: Duration,
    },
}

/// How often a held lock with `mtime_update` is refreshed: a quarter of `max_age` (so three
/// consecutive heartbeats can be delayed before the lock looks stale), but at least every ten
/// minutes, as in Haskell.
pub fn heartbeat_interval(max_age: Duration) -> Duration {
    (max_age / 4).min(Duration::from_secs(10 * 60))
}

/// The background heartbeat of a held lock.
struct Heartbeat {
    /// Dropping the sender wakes the thread and makes it exit.
    stop: Option<mpsc::Sender<()>>,
    thread: Option<std::thread::JoinHandle<()>>,
}

/// An RAII handle to a held lock. Dropping it stops the heartbeat and removes the lock file, if it
/// still belongs to us (mirrors the `ReleaseKey` registered in `acquireLock`).
pub struct LockGuard {
    path: PathBuf,
    /// Unique to this acquisition; written into the lock file.
    token: String,
    /// Set (by the heartbeat or [`LockGuard::verify`]) once the lock file is found not to be ours.
    lost: Arc<AtomicBool>,
    heartbeat: Option<Heartbeat>,
    /// Registration with the signal-cleanup registry, so the lock file is removed even if the
    /// process is killed before this guard drops (see [`crate::cleanup`]).
    cleanup_id: u64,
}

impl LockGuard {
    /// Check that we still hold the lock and refresh its mtime. Call this immediately before an
    /// irreversible step that relies on the lock: if this process was stalled for longer than the
    /// lock's `max_age`, another process may have reclaimed it as stale and be doing the same work.
    pub fn verify(&self) -> NgResult<()> {
        if !self.lost.load(Ordering::SeqCst) && owns(&self.path, &self.token) {
            touch_file(&self.path);
            return Ok(());
        }
        self.lost.store(true, Ordering::SeqCst);
        Err(NgError::new(
            NgErrorType::SystemError,
            format!(
                "Lost lock {}: it was reclaimed by another process (this process may have been \
                 stalled for longer than the lock's expiry time).",
                self.path.display()
            ),
        ))
    }
}

impl Drop for LockGuard {
    fn drop(&mut self) {
        if let Some(mut hb) = self.heartbeat.take() {
            drop(hb.stop.take());
            if let Some(t) = hb.thread.take() {
                let _ = t.join();
            }
        }
        crate::cleanup::unregister(self.cleanup_id);
        // `owns` waits out a reclaimer's brief rename (see `ABSENCE_GRACE`).
        while owns(&self.path, &self.token) {
            let token = &self.token;
            if remove_if(&self.path, |content, _| has_token(content, token)) {
                break;
            }
        }
    }
}

/// Run `act` with `params`'s lock held, mirroring `withLockFile`. If the lock cannot be acquired
/// (only possible with [`WhenExistsStrategy::IfLockedNothing`]) this is a system error, exactly as
/// in Haskell (`throwSystemError "Could not acquire required lock file."`).
pub fn with_lock_file<T>(params: LockParameters, act: impl FnOnce() -> NgResult<T>) -> NgResult<T> {
    with_lock_file_guard(params, |_| act())
}

/// Like [`with_lock_file`], but `act` receives the [`LockGuard`], so it can
/// [`verify`](LockGuard::verify) that it still holds the lock before an irreversible step.
pub fn with_lock_file_guard<T>(
    params: LockParameters,
    act: impl FnOnce(&LockGuard) -> NgResult<T>,
) -> NgResult<T> {
    match acquire_lock(params)? {
        Some(guard) => act(&guard),
        None => Err(NgError::new(
            NgErrorType::SystemError,
            "Could not acquire required lock file.",
        )),
    }
}

/// Atomically create the lock file, mirroring `acquireLock`. Returns `Ok(Some(guard))` on success,
/// `Ok(None)` when the lock is held and the strategy is [`WhenExistsStrategy::IfLockedNothing`], or
/// an error on a retry-exhausted/throw strategy.
pub fn acquire_lock(mut params: LockParameters) -> NgResult<Option<LockGuard>> {
    let token = new_token();
    loop {
        if open_lock_file(&params.lock_fname, &token)? {
            let lost = Arc::new(AtomicBool::new(false));
            let heartbeat = if params.mtime_update {
                Some(spawn_heartbeat(
                    params.lock_fname.clone(),
                    token.clone(),
                    heartbeat_interval(params.max_age),
                    Arc::clone(&lost),
                ))
            } else {
                None
            };
            let cleanup_id = crate::cleanup::register(&params.lock_fname);
            return Ok(Some(LockGuard {
                path: params.lock_fname,
                token,
                lost,
                heartbeat,
                cleanup_id,
            }));
        }
        let Some((content, age)) = read_lock(&params.lock_fname) else {
            // It vanished between the failed create and the check: retry immediately.
            continue;
        };
        if age > params.max_age {
            // Reclaim it, but only if what we remove is this same stale file: a fresh lock created
            // (or a heartbeat that landed) since we looked must be left alone.
            let max_age = params.max_age;
            remove_if(&params.lock_fname, |c, a| c == content && a > max_age);
            continue;
        }
        match params.when_exists {
            WhenExistsStrategy::IfLockedNothing => return Ok(None),
            WhenExistsStrategy::IfLockedThrow(err) => return Err(err),
            WhenExistsStrategy::IfLockedRetry {
                nr_retries,
                time_between,
            } => {
                if nr_retries == 0 {
                    return Err(NgError::new(
                        NgErrorType::SystemError,
                        format!(
                            "Could not obtain lock {} even after waiting for its release.",
                            params.lock_fname.display()
                        ),
                    ));
                }
                std::thread::sleep(time_between);
                params.when_exists = WhenExistsStrategy::IfLockedRetry {
                    nr_retries: nr_retries - 1,
                    time_between,
                };
            }
        }
    }
}

/// A token no other lock acquisition (in this or any other process, on any host) will use.
fn new_token() -> String {
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    let nanos = SystemTime::now()
        .duration_since(SystemTime::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    format!(
        "{}-{}-{}-{}",
        hostname(),
        std::process::id(),
        nanos,
        COUNTER.fetch_add(1, Ordering::Relaxed)
    )
}

fn token_line(token: &str) -> String {
    format!("Owner token: {token}")
}

fn has_token(content: &str, token: &str) -> bool {
    let line = token_line(token);
    content.lines().any(|l| l == line)
}

/// A lock file can be briefly absent while another process, suspecting it is stale, has it renamed
/// aside to check it (see [`remove_if`]); ownership checks wait this long for it to come back.
const ABSENCE_GRACE: Duration = Duration::from_millis(200);

/// Does the lock file at `path` carry `token`? A missing file is waited for (up to
/// [`ABSENCE_GRACE`]) before concluding that it does not.
fn owns(path: &Path, token: &str) -> bool {
    let deadline = Instant::now() + ABSENCE_GRACE;
    loop {
        match fs::read_to_string(path) {
            Ok(c) => return has_token(&c, token),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound && Instant::now() < deadline => {
                std::thread::sleep(Duration::from_millis(10));
            }
            Err(_) => return false,
        }
    }
}

/// Atomically create `path` (mirrors `openLockFile`, which opens with `O_CREAT | O_EXCL`) and write
/// a diagnostic line plus the ownership `token` into it. Returns `Ok(true)` if we created it,
/// `Ok(false)` if it already existed, and propagates any other IO error.
fn open_lock_file(path: &Path, token: &str) -> NgResult<bool> {
    let err = |e: std::io::Error| {
        NgError::new(
            NgErrorType::SystemError,
            format!("Could not create lock file {}: {e}", path.display()),
        )
    };
    match fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(path)
    {
        Ok(mut f) => {
            use std::io::Write;
            // A single write, so a reader sees the token as soon as it sees any content.
            let content = format!(
                "Lock file created for PID {} on hostname {} at time {}\n{}\n",
                std::process::id(),
                hostname(),
                now_string(),
                token_line(token)
            );
            if let Err(e) = f.write_all(content.as_bytes()).and_then(|_| f.flush()) {
                drop(f);
                remove_file_if_exists(path);
                return Err(err(e));
            }
            Ok(true)
        }
        Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => Ok(false),
        Err(e) => Err(err(e)),
    }
}

/// The content and age of the lock file at `path`, or `None` if it does not exist.
fn read_lock(path: &Path) -> Option<(String, Duration)> {
    // The two reads are not atomic, so the result only *suggests* staleness; `remove_if` re-checks
    // both on the file it actually takes.
    let age = file_age(path)?;
    let content = fs::read_to_string(path).ok()?;
    Some((content, age))
}

/// Remove the lock file at `path` only if `pred(content, age)` holds for the file actually removed.
///
/// The file is first renamed to a unique private name — atomic, so it takes exactly one file even if
/// `path` is being replaced concurrently — and then checked. If the check fails it is linked back
/// (which never overwrites a lock created meanwhile) and the private name removed. Returns whether
/// a file was removed.
fn remove_if(path: &Path, pred: impl FnOnce(&str, Duration) -> bool) -> bool {
    let aside = {
        let mut p = path.as_os_str().to_os_string();
        p.push(format!(".{}.removing", new_token()));
        PathBuf::from(p)
    };
    if fs::rename(path, &aside).is_err() {
        // Already gone (or not renameable, in which case there is nothing safe to do).
        return false;
    }
    let ok = match read_lock(&aside) {
        Some((content, age)) => pred(&content, age),
        None => false,
    };
    if ok {
        remove_file_if_exists(&aside);
        return true;
    }
    // Not the file we meant to remove: put it back. If a new lock was created in the meantime, the
    // link fails and the file we took had already been superseded.
    match fs::hard_link(&aside, path) {
        Ok(()) => remove_file_if_exists(&aside),
        Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => remove_file_if_exists(&aside),
        // Filesystems without hard links: fall back to a rename, unless a lock appeared meanwhile.
        Err(_) => {
            if fs::symlink_metadata(path).is_err() {
                let _ = fs::rename(&aside, path);
            } else {
                remove_file_if_exists(&aside);
            }
        }
    }
    false
}

/// Spawn the heartbeat of a held lock: every `interval` (scheduled on the monotonic clock) it
/// refreshes `path`'s mtime, as long as the file still carries `token`. If it does not, the lock was
/// reclaimed by another process: `lost` is set and the heartbeat stops, so it never keeps someone
/// else's lock alive. Mirrors the `mtimeUpdate` `updateloop` in `acquireLock`.
fn spawn_heartbeat(
    path: PathBuf,
    token: String,
    interval: Duration,
    lost: Arc<AtomicBool>,
) -> Heartbeat {
    let (tx, rx) = mpsc::channel::<()>();
    let thread = std::thread::spawn(move || {
        let mut next = Instant::now() + interval;
        loop {
            let wait = next.saturating_duration_since(Instant::now());
            match rx.recv_timeout(wait) {
                Err(mpsc::RecvTimeoutError::Timeout) => {}
                // The guard was dropped.
                _ => return,
            }
            if !owns(&path, &token) {
                lost.store(true, Ordering::SeqCst);
                return;
            }
            touch_file(&path);
            // Schedule from now, so a late wake-up is not followed by a burst of catch-up touches.
            next = Instant::now() + interval;
        }
    });
    Heartbeat {
        stop: Some(tx),
        thread: Some(thread),
    }
}

/// Update `path`'s modification time to now (mirrors `touchFile`). Best-effort; never creates it.
fn touch_file(path: &Path) {
    if let Ok(f) = fs::OpenOptions::new().write(true).open(path) {
        let _ = f.set_modified(SystemTime::now());
    }
}

/// Age of `path` (now − mtime), or `None` if it does not exist (mirrors `fileAge`).
fn file_age(path: &Path) -> Option<Duration> {
    let mtime = fs::metadata(path).ok()?.modified().ok()?;
    SystemTime::now()
        .duration_since(mtime)
        .ok()
        .or(Some(Duration::ZERO))
}

/// Remove `path`, ignoring a "does not exist" error (mirrors `removeFileIfExists`).
pub fn remove_file_if_exists(path: &Path) {
    match fs::remove_file(path) {
        Ok(()) => {}
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(_) => {}
    }
}

/// Best-effort hostname for the diagnostic line; not part of any tested output.
fn hostname() -> String {
    std::env::var("HOSTNAME")
        .ok()
        .filter(|h| !h.is_empty())
        .or_else(|| {
            fs::read_to_string("/proc/sys/kernel/hostname")
                .ok()
                .map(|s| s.trim().to_string())
                .filter(|h| !h.is_empty())
        })
        .unwrap_or_else(|| "unknown".to_string())
}

/// A coarse timestamp for the diagnostic line (Unix seconds); not part of any tested output.
fn now_string() -> String {
    match SystemTime::now().duration_since(SystemTime::UNIX_EPOCH) {
        Ok(d) => format!("{} (unix seconds)", d.as_secs()),
        Err(_) => "unknown".to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tmp_lock(name: &str) -> PathBuf {
        let mut p = std::env::temp_dir();
        p.push(format!(
            "ngless-lockfile-test-{}-{}",
            std::process::id(),
            name
        ));
        remove_file_if_exists(&p);
        p
    }

    #[test]
    fn acquire_release_round_trip() {
        let path = tmp_lock("round-trip");
        let params = LockParameters {
            lock_fname: path.clone(),
            max_age: Duration::from_secs(300),
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update: false,
        };
        {
            let guard = acquire_lock(params).unwrap();
            assert!(guard.is_some(), "should acquire a fresh lock");
            assert!(path.exists(), "lock file present while held");
        }
        assert!(!path.exists(), "lock file removed on guard drop");
    }

    #[test]
    fn second_acquire_sees_held_lock() {
        let path = tmp_lock("held");
        let mk = |strategy| LockParameters {
            lock_fname: path.clone(),
            max_age: Duration::from_secs(300),
            when_exists: strategy,
            mtime_update: false,
        };
        let _held = acquire_lock(mk(WhenExistsStrategy::IfLockedNothing))
            .unwrap()
            .expect("first acquire wins");
        // A second attempt with IfLockedNothing gives None (it is current and not stale).
        let second = acquire_lock(mk(WhenExistsStrategy::IfLockedNothing)).unwrap();
        assert!(second.is_none(), "second acquire backs off");
        // IfLockedThrow surfaces the error.
        let err = acquire_lock(mk(WhenExistsStrategy::IfLockedThrow(NgError::new(
            NgErrorType::SystemError,
            "boom",
        ))));
        assert!(err.is_err());
    }

    #[test]
    fn stale_lock_is_reclaimed() {
        let path = tmp_lock("stale");
        // Pre-create a lock file and backdate its mtime well past max_age.
        fs::write(&path, b"old").unwrap();
        let old = SystemTime::now() - Duration::from_secs(10_000);
        fs::OpenOptions::new()
            .write(true)
            .open(&path)
            .unwrap()
            .set_modified(old)
            .unwrap();
        let params = LockParameters {
            lock_fname: path.clone(),
            max_age: Duration::from_secs(300),
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update: false,
        };
        let guard = acquire_lock(params).unwrap();
        assert!(guard.is_some(), "a stale lock is removed and re-acquired");
        drop(guard);
        assert!(!path.exists());
    }

    #[test]
    fn with_lock_file_runs_action() {
        let path = tmp_lock("with");
        let params = LockParameters {
            lock_fname: path.clone(),
            max_age: Duration::from_secs(300),
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update: false,
        };
        let out = with_lock_file(params, || Ok(42)).unwrap();
        assert_eq!(out, 42);
        assert!(!path.exists(), "lock released after the action");
    }

    fn backdate(path: &Path, secs: u64) {
        fs::OpenOptions::new()
            .write(true)
            .open(path)
            .unwrap()
            .set_modified(SystemTime::now() - Duration::from_secs(secs))
            .unwrap();
    }

    #[test]
    fn heartbeat_is_shorter_than_expiry() {
        for secs in [1, 300, 3600, 36 * 3600] {
            let max_age = Duration::from_secs(secs);
            let hb = heartbeat_interval(max_age);
            assert!(
                hb * 3 < max_age,
                "heartbeat {hb:?} too slow for {max_age:?}"
            );
        }
        // The download locks: five minutes' expiry.
        assert_eq!(
            heartbeat_interval(Duration::from_secs(300)),
            Duration::from_secs(75)
        );
    }

    #[test]
    fn old_owner_does_not_remove_replacement_lock() {
        let path = tmp_lock("replacement");
        let mk = || LockParameters {
            lock_fname: path.clone(),
            max_age: Duration::from_secs(300),
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update: false,
        };
        let old = acquire_lock(mk()).unwrap().expect("first acquire wins");
        // The old owner stalls past max_age; a second process reclaims the lock.
        backdate(&path, 10_000);
        let new = acquire_lock(mk()).unwrap().expect("stale lock reclaimed");
        assert!(old.verify().is_err(), "old owner sees it lost the lock");
        assert!(new.verify().is_ok());
        drop(old);
        assert!(path.exists(), "old owner left the replacement lock alone");
        assert!(new.verify().is_ok());
        assert!(
            acquire_lock(mk()).unwrap().is_none(),
            "replacement lock still excludes others"
        );
        drop(new);
        assert!(!path.exists());
        // No private `.removing` leftovers.
        let dir = path.parent().unwrap();
        let prefix = path.file_name().unwrap().to_string_lossy().to_string();
        let leftovers: Vec<_> = fs::read_dir(dir)
            .unwrap()
            .filter_map(|e| e.ok())
            .map(|e| e.file_name().to_string_lossy().to_string())
            .filter(|n| n.starts_with(&prefix))
            .collect();
        assert!(leftovers.is_empty(), "leftovers: {leftovers:?}");
    }

    #[test]
    fn reclamation_spares_a_refreshed_lock() {
        let path = tmp_lock("refreshed");
        fs::write(&path, "Owner token: someone\n").unwrap();
        backdate(&path, 10_000);
        let (content, age) = read_lock(&path).unwrap();
        assert!(age > Duration::from_secs(300));
        // The owner's heartbeat lands between our staleness check and the removal.
        touch_file(&path);
        assert!(!remove_if(&path, |c, a| c == content && a > Duration::from_secs(300)));
        assert!(path.exists(), "the refreshed lock was put back");
        // A different (fresh) lock replacing it is also spared.
        fs::write(&path, "Owner token: someone-else\n").unwrap();
        backdate(&path, 10_000);
        assert!(!remove_if(&path, |c, _| c == content));
        assert_eq!(
            fs::read_to_string(&path).unwrap(),
            "Owner token: someone-else\n"
        );
        remove_file_if_exists(&path);
    }

    #[test]
    fn heartbeat_keeps_a_long_critical_section_locked() {
        let path = tmp_lock("heartbeat");
        let max_age = Duration::from_millis(800);
        let mk = |mtime_update| LockParameters {
            lock_fname: path.clone(),
            max_age,
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update,
        };
        let held = acquire_lock(mk(true)).unwrap().expect("first acquire wins");
        let start = Instant::now();
        // Hold for several times max_age; nobody may reclaim it meanwhile.
        while start.elapsed() < max_age * 4 {
            assert!(
                acquire_lock(mk(false)).unwrap().is_none(),
                "lock reclaimed while its owner was alive"
            );
            std::thread::sleep(Duration::from_millis(50));
        }
        assert!(held.verify().is_ok());
        drop(held);
        assert!(!path.exists());
    }

    #[test]
    fn heartbeat_detects_loss() {
        let path = tmp_lock("loss");
        let held = acquire_lock(LockParameters {
            lock_fname: path.clone(),
            max_age: Duration::from_millis(400),
            when_exists: WhenExistsStrategy::IfLockedNothing,
            mtime_update: true,
        })
        .unwrap()
        .unwrap();
        // Someone else's lock replaces ours.
        fs::write(&path, "Owner token: intruder\n").unwrap();
        std::thread::sleep(Duration::from_millis(300));
        assert!(held.lost.load(Ordering::SeqCst), "heartbeat noticed");
        let before = fs::metadata(&path).unwrap().modified().unwrap();
        std::thread::sleep(Duration::from_millis(300));
        assert_eq!(
            fs::metadata(&path).unwrap().modified().unwrap(),
            before,
            "heartbeat no longer refreshes someone else's lock"
        );
        assert!(held.verify().is_err());
        drop(held);
        assert_eq!(
            fs::read_to_string(&path).unwrap(),
            "Owner token: intruder\n"
        );
        remove_file_if_exists(&path);
    }

    /// Many contenders (each acquisition has its own token, so threads behave like separate
    /// processes) with an expiry shorter than the critical section: mutual exclusion must hold.
    #[test]
    fn contention_with_short_expiry_is_mutually_exclusive() {
        use std::sync::atomic::AtomicUsize;
        let path = tmp_lock("contention");
        let inside = Arc::new(AtomicUsize::new(0));
        let done = Arc::new(AtomicUsize::new(0));
        let threads: Vec<_> = (0..6)
            .map(|_| {
                let path = path.clone();
                let inside = Arc::clone(&inside);
                let done = Arc::clone(&done);
                std::thread::spawn(move || {
                    let params = LockParameters {
                        lock_fname: path,
                        max_age: Duration::from_millis(400),
                        when_exists: WhenExistsStrategy::IfLockedRetry {
                            nr_retries: 10_000,
                            time_between: Duration::from_millis(20),
                        },
                        mtime_update: true,
                    };
                    with_lock_file_guard(params, |lock| {
                        assert_eq!(inside.fetch_add(1, Ordering::SeqCst), 0, "two holders");
                        std::thread::sleep(Duration::from_millis(700));
                        lock.verify()?;
                        inside.fetch_sub(1, Ordering::SeqCst);
                        done.fetch_add(1, Ordering::SeqCst);
                        Ok(())
                    })
                    .unwrap();
                })
            })
            .collect();
        for t in threads {
            t.join().unwrap();
        }
        assert_eq!(done.load(Ordering::SeqCst), 6);
        assert!(!path.exists());
    }
}
