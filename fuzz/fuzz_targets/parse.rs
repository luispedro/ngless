//! Tokenizer + parser: arbitrary input must give `Ok` or an `Err`, never a panic, overflow or hang.
#![no_main]

use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    let Ok(text) = std::str::from_utf8(data) else {
        return;
    };
    let _ = ngless::tokens::tokenize("fuzz.ngl", text);
    // Both modes: a script file must declare its version, an inline (`-e`) script need not.
    let _ = ngless::parser::parse_ngless("fuzz.ngl", true, text);
    let _ = ngless::parser::parse_ngless("inline", false, text);
});
