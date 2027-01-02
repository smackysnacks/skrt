#![no_main]

use libfuzzer_sys::fuzz_target;
use skrt::{Coordinates, Srt, Timestamp};

// Subtitles built from arbitrary text must serialize to a file that parses back
// to the same number of subtitles, and serializing that again must be lossless.
fuzz_target!(|subtitles: Vec<(usize, Option<[u32; 4]>, &str)>| {
    let mut srt = Srt::new();
    for (&(_, _, text), millis) in subtitles.iter().zip(0..) {
        let start = Timestamp::from_millis(millis).unwrap();
        let end = Timestamp::from_millis(millis + 1).unwrap();
        srt.add_subtitle(start, end, text.into());
    }
    for (subtitle, &(seq, coordinates, _)) in srt.iter_mut().zip(&subtitles) {
        subtitle.set_seq(seq);
        subtitle.set_coordinates(coordinates.map(|[x1, x2, y1, y2]| Coordinates {
            x1,
            x2,
            y1,
            y2,
        }));
    }

    let serialized = srt.serialize();
    let parsed = Srt::try_parse(&serialized).unwrap();
    assert_eq!(srt.subtitles().len(), parsed.subtitles().len());

    for (original, parsed) in srt.iter().zip(&parsed) {
        assert_eq!(original.seq(), parsed.seq());
        assert_eq!(original.start(), parsed.start());
        assert_eq!(original.end(), parsed.end());
        assert_eq!(original.coordinates(), parsed.coordinates());

        // only blank lines and line endings may differ, and a space may be added before
        // a sequence number that's followed by timestamps
        let original = text_lines(original.text());
        let parsed = text_lines(parsed.text());
        assert_eq!(original.len(), parsed.len());
        for (i, (&before, after)) in original.iter().zip(parsed).enumerate() {
            if before != after {
                assert_eq!(Some(before), after.strip_prefix(' '));
                assert!(before.starts_with(|c: char| c.is_ascii_digit()));
                assert!(original[i + 1].contains(" --> "));
            }
        }
    }

    assert_eq!(serialized, parsed.serialize());
});

/// Returns the lines of `text` that aren't blank, without their line endings.
fn text_lines(text: &str) -> Vec<&str> {
    text.split('\n')
        .map(|line| line.trim_end_matches('\r'))
        .filter(|line| !line.trim_matches([' ', '\t']).is_empty())
        .collect()
}
