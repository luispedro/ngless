//! "Did you mean ...?" suggestions for misspelled names, mirroring
//! `NGLess/Utils/Suggestion.hs`.
//!
//! When a user types a function/variable/argument/symbol/file name that does not exist, we try to
//! point them at the closest legal option. The matching strategy (in priority order) is:
//!
//! 1. **case-insensitive match** — same spelling, different case (ngless is case-sensitive);
//! 2. **prefix match** — what the user typed is a prefix of a legal option;
//! 3. **closest match** — Levenshtein edit distance ≤ 2.
//!
//! The first option that matches under each strategy wins, so results follow the order of the
//! `possible` list (`firstJust` in Haskell).

/// A suggestion: the text to suggest, plus a human-readable reason.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Suggestion {
    /// Suggested (legal) text.
    pub suggestion: String,
    /// Why this is being suggested (e.g. "closest match").
    pub reason: String,
}

/// Given what the user typed and the list of legal options, attempt to find a suggestion.
///
/// See also [`suggestion_message`]. Mirrors `findSuggestion`.
pub fn find_suggestion<S: AsRef<str>>(used: &str, possible: &[S]) -> Option<Suggestion> {
    let match_case = possible.iter().find_map(|s| {
        let s = s.as_ref();
        (used.to_lowercase() == s.to_lowercase()).then(|| Suggestion {
            suggestion: s.to_string(),
            reason: "note that ngless is case-sensitive".to_string(),
        })
    });
    let prefix_match = || {
        possible.iter().find_map(|s| {
            let s = s.as_ref();
            s.starts_with(used).then(|| Suggestion {
                suggestion: s.to_string(),
                reason: "prefix match".to_string(),
            })
        })
    };
    // The closest option within an edit distance of 2 (the first one, among equally close).
    let best_match = || {
        possible
            .iter()
            .map(|s| (edit_distance(used, s.as_ref()), s.as_ref()))
            .filter(|(d, _)| *d <= 2)
            .min_by_key(|(d, _)| *d)
            .map(|(_, s)| Suggestion {
                suggestion: s.to_string(),
                reason: "closest match".to_string(),
            })
    };
    // Each word abbreviates the corresponding word of an option: `keep-temp-files` for
    // `keep-temporary-files`, `min_qual_val` for `min_quality_value`.
    let abbreviation = || {
        let words = |s: &str| -> Vec<String> {
            s.split(['-', '_'])
                .filter(|w| !w.is_empty())
                .map(str::to_string)
                .collect()
        };
        let uw = words(used);
        possible.iter().find_map(|s| {
            let s = s.as_ref();
            let sw = words(s);
            (!uw.is_empty()
                && uw.len() == sw.len()
                && uw.iter().zip(&sw).all(|(u, w)| w.starts_with(u.as_str())))
            .then(|| Suggestion {
                suggestion: s.to_string(),
                reason: "abbreviation".to_string(),
            })
        })
    };
    match_case
        .or_else(prefix_match)
        .or_else(best_match)
        .or_else(abbreviation)
}

/// Like [`find_suggestion`], but returns a ready-to-append message (or the empty string if no
/// suggestion is found). Mirrors `suggestionMessage`.
pub fn suggestion_message<S: AsRef<str>>(used: &str, valid: &[S]) -> String {
    match find_suggestion(used, valid) {
        None => String::new(),
        Some(Suggestion { suggestion, reason }) => {
            format!("Did you mean '{suggestion}' ({reason})?")
        }
    }
}

/// Check that `fname` exists and is readable, returning an error message (with a "did you mean"
/// suggestion drawn from the sibling directory entries) when it is not. Mirrors `checkFileReadable`
/// in `Utils/Suggestion.hs`: a missing file is reported with a suggestion, an existing but
/// unreadable file with a permissions message, and a readable file yields `None`.
///
/// Besides regular files, anything else that can be read (a pipe, such as a process substitution
/// `<(zcat a.fq.gz)`, or a device) is accepted, but not opened: opening and closing the only
/// reader of a pipe would make the program writing to it fail.
pub fn check_file_readable(fname: &str) -> Option<String> {
    let path = std::path::Path::new(fname);
    let metadata = std::fs::metadata(path);
    if let Ok(m) = &metadata {
        if m.is_dir() {
            return Some(format!("`{fname}` is a directory, not a file."));
        }
        if !m.is_file() {
            return None;
        }
    }
    if metadata.is_err() {
        // Offer the closest sibling filename as a suggestion (mirrors `getDirectoryContents` on the
        // parent directory, ignoring IO errors).
        let existing: Vec<String> = std::fs::read_dir(take_directory(fname))
            .map(|rd| {
                rd.filter_map(|e| e.ok().map(|e| e.file_name().to_string_lossy().into_owned()))
                    .collect()
            })
            .unwrap_or_default();
        Some(format!(
            "File `{fname}` does not exist. {}",
            suggestion_message(fname, &existing)
        ))
    } else if std::fs::File::open(path).is_err() {
        Some(format!(
            "File `{fname}` is not readable (permissions problem)."
        ))
    } else {
        None
    }
}

/// `System.FilePath.takeDirectory`: the directory portion of a path, or "." when there is none.
fn take_directory(path: &str) -> String {
    match path.rfind('/') {
        None => ".".to_string(),
        Some(0) => "/".to_string(),
        Some(i) => path[..i].to_string(),
    }
}

/// Levenshtein edit distance between two strings, with unit costs for insertion, deletion and
/// substitution (matching `Text.EditDistance`'s `defaultEditCosts`). Operates on Unicode scalar
/// values (`char`), as Haskell's does on `Char`.
fn edit_distance(a: &str, b: &str) -> usize {
    let a: Vec<char> = a.chars().collect();
    let b: Vec<char> = b.chars().collect();
    // Single-row dynamic programming over the edit-distance matrix.
    let mut prev: Vec<usize> = (0..=b.len()).collect();
    let mut cur = vec![0; b.len() + 1];
    for (i, &ca) in a.iter().enumerate() {
        cur[0] = i + 1;
        for (j, &cb) in b.iter().enumerate() {
            let cost = if ca == cb { 0 } else { 1 };
            cur[j + 1] = (prev[j + 1] + 1) // deletion
                .min(cur[j] + 1) // insertion
                .min(prev[j] + cost); // substitution
        }
        std::mem::swap(&mut prev, &mut cur);
    }
    prev[b.len()]
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn file_readable_accepts_pipes_and_rejects_directories() {
        let dir = std::env::temp_dir().join(format!("ngless-readable-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let d = dir.to_string_lossy().into_owned();
        assert!(check_file_readable(&d).unwrap().contains("is a directory"));

        let file = dir.join("a.fq");
        std::fs::write(&file, b"").unwrap();
        assert_eq!(check_file_readable(&file.to_string_lossy()), None);

        // A pipe (e.g. a process substitution) is accepted without being opened: opening it
        // would block, as nothing writes to it.
        let fifo = dir.join("pipe.fq");
        let c = std::ffi::CString::new(fifo.to_string_lossy().into_owned()).unwrap();
        assert_eq!(unsafe { libc::mkfifo(c.as_ptr(), 0o600) }, 0);
        assert_eq!(check_file_readable(&fifo.to_string_lossy()), None);

        let missing = dir.join("missing.fq");
        assert!(check_file_readable(&missing.to_string_lossy())
            .unwrap()
            .contains("does not exist"));
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn suggests_the_closest_and_abbreviations() {
        // The closest candidate wins, not the first one within the distance.
        let s = find_suggestion("colr", &["clr", "color"]).unwrap();
        assert_eq!(s.suggestion, "clr");
        let s = find_suggestion("colour", &["count", "color"]).unwrap();
        assert_eq!(s.suggestion, "color");
        let s = find_suggestion("--keep-temp-files", &["--keep-temporary-files"]).unwrap();
        assert_eq!(s.suggestion, "--keep-temporary-files");
        assert!(find_suggestion("--tempdir", &["--temporary-directory"]).is_none());
    }

    #[test]
    fn edit_distance_basics() {
        assert_eq!(edit_distance("", ""), 0);
        assert_eq!(edit_distance("abc", "abc"), 0);
        assert_eq!(edit_distance("abc", "abd"), 1); // substitution
        assert_eq!(edit_distance("abc", "ab"), 1); // deletion
        assert_eq!(edit_distance("ab", "abc"), 1); // insertion
        assert_eq!(edit_distance("kitten", "sitting"), 3);
    }

    #[test]
    fn case_insensitive_takes_priority() {
        let opts = ["sacCer3", "hg19"];
        let s = find_suggestion("saccer3", &opts).unwrap();
        assert_eq!(s.suggestion, "sacCer3");
        assert_eq!(s.reason, "note that ngless is case-sensitive");
    }

    #[test]
    fn prefix_match() {
        let opts = ["preprocess", "process"];
        let s = find_suggestion("prepro", &opts).unwrap();
        assert_eq!(s.suggestion, "preprocess");
        assert_eq!(s.reason, "prefix match");
    }

    #[test]
    fn closest_match_within_two_edits() {
        let opts = ["reference", "fafile"];
        let s = find_suggestion("referense", &opts).unwrap();
        assert_eq!(s.suggestion, "reference");
        assert_eq!(s.reason, "closest match");
    }

    #[test]
    fn no_suggestion_when_far() {
        let opts = ["reference", "fafile"];
        assert!(find_suggestion("xyzzy", &opts).is_none());
        assert_eq!(suggestion_message("xyzzy", &opts), "");
    }

    #[test]
    fn message_format() {
        let opts = ["count"];
        assert_eq!(
            suggestion_message("conut", &opts),
            "Did you mean 'count' (closest match)?"
        );
    }
}
