//! Checks how the library handles the files in `tests/samples`.
//!
//! Every file in there must parse. There's no need to list new ones anywhere.
//!
//! The samples of a scene in a bike shop and `edge-cases.srt` are free to use, and
//! from <https://dualsubtitles.io/formats/sample-subtitle-files>.

mod reference;

use skrt::{Srt, Timestamp};
use std::{fs, path::Path};

/// Decodes a file, which the library leaves to its users.
///
/// Files that are neither UTF-8 nor UTF-16 lose their non-ASCII characters, but
/// everything apart from the text is ASCII anyway.
fn decode(bytes: &[u8]) -> String {
    let utf16 = |unit: fn([u8; 2]) -> u16| {
        let units: Vec<_> = bytes.as_chunks().0.iter().map(|&b| unit(b)).collect();
        String::from_utf16_lossy(&units)
    };
    match bytes {
        [0xff, 0xfe, ..] => utf16(u16::from_le_bytes),
        [0xfe, 0xff, ..] => utf16(u16::from_be_bytes),
        _ => String::from_utf8_lossy(bytes).into_owned(),
    }
}

/// Checks a single sample, returning a description of the problem if there is one.
fn check(input: &str) -> Result<(), String> {
    let parsed = Srt::try_parse(input);
    let fields = parsed.as_ref().map(|srt| {
        let fields = srt.iter().map(|s| (s.seq(), s.start(), s.end(), s.text()));
        fields.collect::<Vec<_>>()
    });
    let (actual, expected) = (fields.map_err(Clone::clone), reference::parse(input));
    if actual != expected {
        return Err(format!(
            "parsed differently than by the reference\n  expected: {expected:?}\n  actual: {actual:?}"
        ));
    }

    let srt = parsed.map_err(|e| format!("didn't parse: {e}"))?;
    let serialized = srt.serialize();
    if serialized != reference::serialize(&srt) {
        return Err("serialized differently than by the reference".into());
    }
    if Srt::try_parse(&serialized).map(|srt| contents(&srt)) != Ok(contents(&srt)) {
        return Err("changed by being serialized and parsed again".into());
    }
    Ok(())
}

/// Returns everything in `srt` except for blank lines and line endings, which may be
/// removed from text when it's serialized.
fn contents(srt: &Srt<'_>) -> Vec<(usize, Timestamp, Timestamp, Vec<String>)> {
    let lines = |text: &str| {
        let lines = text.split('\n').map(|line| line.trim_end_matches('\r'));
        let lines = lines.filter(|line| !line.trim_matches([' ', '\t']).is_empty());
        lines.map(str::to_owned).collect()
    };
    srt.iter()
        .map(|s| (s.seq(), s.start(), s.end(), lines(s.text())))
        .collect()
}

#[test]
fn samples() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/samples");
    let entries = fs::read_dir(dir).unwrap();
    let mut paths: Vec<_> = entries.map(|entry| entry.unwrap().path()).collect();
    paths.sort();
    assert!(!paths.is_empty());

    // report every problem at once, so that it's easy to add lots of files
    let mut problems = Vec::new();
    for path in paths {
        let bytes = fs::read(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        if let Err(problem) = check(&decode(&bytes)) {
            let name = path.file_name().unwrap().display();
            problems.push(format!("{name}: {problem}"));
        }
    }
    assert!(problems.is_empty(), "\n{}", problems.join("\n"));
}

/// Checks the sample with the most deviations against how its authors read it, which
/// is explained at <https://dualsubtitles.io/formats/srt>.
#[test]
fn edge_cases() {
    let data = include_str!("samples/edge-cases.srt");
    let srt = Srt::try_parse(data).unwrap();
    let subtitles: Vec<_> = srt
        .iter()
        .map(|s| {
            (
                s.seq(),
                s.start().to_millis(),
                s.end().to_millis(),
                s.text(),
            )
        })
        .collect();
    assert_eq!(
        [
            (
                1,
                1_500,
                3_000,
                "<font color=\"#ffe36e\">Ticket</font> {\\an8}number?"
            ),
            (2, 3_400, 4_600, "42"),
            (3, 5_000, 7_000, "Line one\r\n\r\nline after a blank line"),
            (4, 7_200, 9_000, "No blank line before this cue's number."),
            (5, 3_723_450, 3_725_900, "A cue after the one-hour mark."),
        ],
        subtitles[..]
    );
}
