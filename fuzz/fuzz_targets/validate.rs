//! The whole `ngless -n` (validate-only) path, run in-process through the real command-line entry
//! point: load → parse → version gate → module loading → type check → validate → IO validation.
//! Whatever the script, it must end with an exit code (0 or 1), never a panic, overflow or hang.
//!
//! The first input byte selects how the script is given (the rest is the script):
//!   bit 0: as a script file (raw bytes, so invalid UTF-8 is exercised too) instead of inline
//!   bit 1: add `-p/--print-last` (wraps the last expression in `write(..., ofile=STDOUT)`)
//!
//! Validation is not free of side effects: importing a known module that is not installed
//! downloads it. So each fuzzing process runs in a sandbox directory of its own: the data
//! directories and temporary directory point into it (through a configuration file), and the
//! download URL refuses connections, so nothing is fetched and nothing is written elsewhere.
#![no_main]

use libfuzzer_sys::fuzz_target;
use std::path::PathBuf;
use std::sync::OnceLock;

struct Sandbox {
    dir: PathBuf,
    config: String,
}

fn sandbox() -> &'static Sandbox {
    static SANDBOX: OnceLock<Sandbox> = OnceLock::new();
    SANDBOX.get_or_init(|| {
        let dir = std::env::temp_dir().join(format!("ngless-fuzz-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        for sub in ["user-data", "global-data", "tmp"] {
            std::fs::create_dir_all(dir.join(sub)).expect("could not create the fuzz sandbox");
        }
        // Port 9 (discard) on localhost: the connection is refused at once.
        let unreachable = "http://127.0.0.1:9";
        // The environment variable takes precedence over the configuration file.
        std::env::set_var("NGLESS_DOWNLOAD_BASE_URL", unreachable);
        let config = dir.join("ngless.conf");
        std::fs::write(
            &config,
            format!(
                "user-data-directory = \"{}\"\nglobal-data-directory = \"{}\"\n\
                 temporary-directory = \"{}\"\ndownload-url = \"{unreachable}\"\n",
                dir.join("user-data").display(),
                dir.join("global-data").display(),
                dir.join("tmp").display(),
            ),
        )
        .expect("could not write the fuzz configuration");
        Sandbox {
            config: config.to_string_lossy().into_owned(),
            dir,
        }
    })
}

fuzz_target!(|data: &[u8]| {
    let Some((&flags, script)) = data.split_first() else {
        return;
    };
    let sandbox = sandbox();
    let mut args: Vec<String> = vec![
        format!("--config-file={}", sandbox.config),
        "--quiet".into(),
        "--no-create-report".into(),
        "--validate-only".into(),
    ];
    if flags & 2 != 0 {
        args.push("--print-last".into());
    }
    if flags & 1 != 0 {
        let path = sandbox.dir.join("script.ngl");
        std::fs::write(&path, script).expect("could not write the fuzz script file");
        args.push(path.to_string_lossy().into_owned());
    } else {
        let Ok(text) = std::str::from_utf8(script) else {
            return;
        };
        // A script that looks like a flag (`--version`, `--download-demo`, ...) must still be
        // taken as the script.
        args.push("-e".into());
        args.push(text.into());
    }
    let code = ngless::run(&args);
    // The command line runs one script per process; here, the buffer of messages kept for the
    // HTML report would grow with every run.
    ngless::output::clear_recorded_output();
    assert!(code == 0 || code == 1, "unexpected exit code {code}");
});
