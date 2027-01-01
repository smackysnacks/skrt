#![no_main]

use libfuzzer_sys::fuzz_target;
use skrt::{Srt, Timestamp};

// Subtitles built from arbitrary text must serialize to a file that parses back
// to the same number of subtitles, and serializing that again must be lossless.
fuzz_target!(|texts: Vec<&str>| {
    let mut srt = Srt::new();
    for (text, millis) in texts.iter().copied().zip(0..) {
        let start = Timestamp::from_millis(millis).unwrap();
        let end = Timestamp::from_millis(millis + 1).unwrap();
        srt.add_subtitle(start, end, text.into());
    }

    let serialized = srt.serialize();
    let parsed = Srt::try_parse(&serialized).unwrap();
    assert_eq!(srt.subtitles().len(), parsed.subtitles().len());

    for (original, parsed) in srt.iter().zip(&parsed) {
        assert_eq!(original.seq(), parsed.seq());
        assert_eq!(original.start(), parsed.start());
        assert_eq!(original.end(), parsed.end());

        // only blank lines, line endings, and spaces before numbers may differ
        assert_eq!(text_lines(original.text()), text_lines(parsed.text()));
    }

    assert_eq!(serialized, parsed.serialize());
});

/// Returns the lines of `text` that aren't blank, without their line endings or the
/// spaces before them.
fn text_lines(text: &str) -> Vec<&str> {
    text.split('\n')
        .map(|line| line.trim_end_matches('\r').trim_start_matches(' '))
        .filter(|line| !line.trim_matches([' ', '\t']).is_empty())
        .collect()
}
