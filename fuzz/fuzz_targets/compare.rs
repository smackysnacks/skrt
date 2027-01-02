#![no_main]

#[path = "../../tests/reference/mod.rs"]
mod reference;

use libfuzzer_sys::fuzz_target;
use skrt::{Coordinates, Srt, Timestamp};

// The optimized implementation must do exactly what the simple one does.
fuzz_target!(|data: &str| {
    let parsed = Srt::try_parse(data);
    assert_eq!(reference::parse(data), reference::fields(&parsed));

    // also serialize the input as text, since parsed text rarely has to be changed
    let mut srt = parsed.unwrap_or_default();
    let time = Timestamp::from_millis(data.len() as u64 * 7_654_321 % 360_000_000).unwrap();
    srt.add_subtitle(time, time, data.into());
    let n = (data.len() as u32).wrapping_mul(7_654_321);
    let (x1, x2, y1, y2) = (n, n >> 8, n >> 16, n >> 24);
    for subtitle in srt.iter_mut().rev().take(data.len() % 2) {
        subtitle.set_coordinates(Some(Coordinates { x1, x2, y1, y2 }));
    }
    assert_eq!(reference::serialize(&srt), srt.serialize());
});
