#![no_main]

#[path = "../../tests/reference/mod.rs"]
mod reference;

use libfuzzer_sys::fuzz_target;
use skrt::{Srt, Timestamp};

// The optimized implementation must do exactly what the simple one does.
fuzz_target!(|data: &str| {
    let parsed = Srt::try_parse(data);
    let fields = parsed.as_ref().map(|srt| {
        let fields = srt.iter().map(|s| (s.seq(), s.start(), s.end(), s.text()));
        fields.collect::<Vec<_>>()
    });
    assert_eq!(reference::parse(data), fields.map_err(Clone::clone));

    // also serialize the input as text, since parsed text rarely has to be changed
    let mut srt = parsed.unwrap_or_default();
    let time = Timestamp::from_millis(data.len() as u64 * 7_654_321 % 360_000_000).unwrap();
    srt.add_subtitle(time, time, data.into());
    assert_eq!(reference::serialize(&srt), srt.serialize());
});
