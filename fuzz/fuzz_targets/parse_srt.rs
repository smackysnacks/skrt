#![no_main]

use libfuzzer_sys::fuzz_target;
use skrt::Srt;

// Anything that parses must survive being serialized and parsed again, except that
// blank lines may be removed from text that contains empty ones.
fuzz_target!(|data: &str| {
    if let Ok(srt) = Srt::try_parse(data) {
        let serialized = srt.serialize();
        let reparsed = Srt::try_parse(&serialized).unwrap();
        assert_eq!(srt.subtitles().len(), reparsed.subtitles().len());
        for (before, after) in srt.iter().zip(&reparsed) {
            let mut lines = before.text().split('\n').skip(1);
            if lines.any(|line| line.trim_end_matches('\r').is_empty()) {
                assert_eq!(
                    (before.seq(), before.start(), before.end()),
                    (after.seq(), after.start(), after.end())
                );
                assert!(text_lines(before.text()).eq(text_lines(after.text())));
            } else {
                assert_eq!(before, after);
            }
        }
        assert_eq!(serialized, reparsed.serialize());
    }
});

/// Returns the lines of `text` that aren't blank, without their line endings.
fn text_lines(text: &str) -> impl Iterator<Item = &str> {
    text.split('\n')
        .map(|line| line.trim_end_matches('\r'))
        .filter(|line| !line.trim_matches([' ', '\t']).is_empty())
}
