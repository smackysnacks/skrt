//! Checks how the library handles the files in `tests/samples`, `tests/invalid` and
//! `tests/merged`.
//!
//! There's no need to list new ones anywhere:
//! - The ones in `samples` must parse.
//! - The ones in `invalid` must not. The text file next to each of them contains the
//!   description of the error.
//! - The ones in `merged` contain something malformed that's taken for text, because
//!   there's no empty line before it. So there isn't any error, and the text file next
//!   to each of them lists the subtitles instead.
//!
//! The samples of a scene in a bike shop and `edge-cases.srt` are free to use, and
//! from <https://dualsubtitles.io/formats/sample-subtitle-files>.

mod reference;

use skrt::Srt;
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
    let (actual, expected) = (reference::fields(&parsed), reference::parse(input));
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
    if Srt::try_parse(&serialized) != Ok(srt) {
        return Err("changed by being serialized and parsed again".into());
    }
    Ok(())
}

/// Checks that the text file next to the sample at `path` contains `actual`.
fn check_text_file(path: &Path, actual: &str) -> Result<(), String> {
    let path = path.with_extension("txt");
    let expected = fs::read_to_string(&path).unwrap_or_else(|e| format!("({e})\n"));
    if actual != expected {
        let name = path.file_name().unwrap().display();
        return Err(format!(
            "different than in {name}\nexpected:\n{expected}actual:\n{actual}"
        ));
    }
    Ok(())
}

/// Runs `check` with the path and contents of every sample in a directory.
fn check_all(dir: &str, check: impl Fn(&Path, &str) -> Result<(), String>) {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join(dir);
    let entries = fs::read_dir(dir).unwrap();
    let mut paths: Vec<_> = entries.map(|entry| entry.unwrap().path()).collect();
    paths.retain(|path| path.extension().is_some_and(|extension| extension == "srt"));
    paths.sort();
    assert!(!paths.is_empty());

    // report every problem at once, so that it's easy to add lots of files
    let mut problems = Vec::new();
    for path in paths {
        let bytes = fs::read(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        if let Err(problem) = check(&path, &decode(&bytes)) {
            let name = path.file_name().unwrap().display();
            problems.push(format!("{name}: {problem}"));
        }
    }
    assert!(problems.is_empty(), "\n{}", problems.join("\n"));
}

#[test]
fn samples() {
    check_all("tests/samples", |_, input| check(input));
}

#[test]
fn invalid() {
    check_all("tests/invalid", |path, input| {
        let Err(err) = Srt::try_parse(input) else {
            return Err("parsed, but shouldn't have".into());
        };
        let expected = reference::parse(input);
        if expected != Err(err.clone()) {
            return Err(format!("{err:?}, but the reference returned {expected:?}"));
        }
        check_text_file(path, &(err.describe(input) + "\n"))
    });
}

#[test]
fn merged() {
    check_all("tests/merged", |path, input| {
        check(input)?;
        let srt = Srt::try_parse(input).unwrap();
        let subtitles = srt.iter().map(|s| format!("{}: {:?}\n", s.seq(), s.text()));
        check_text_file(path, &subtitles.collect::<String>())
    });
}

/// Checks the sample with the most deviations against how its authors read it, which
/// is explained at <https://dualsubtitles.io/formats/srt>.
///
/// There are two differences:
/// - They keep the empty line within its text, like some players do. Here it ends the
///   subtitle, so this only checks the rest.
/// - They read `00:00:01,5` as one and a half seconds. Here it's 5 milliseconds after
///   the first second, like in FFmpeg and VLC.
#[test]
fn edge_cases() {
    let data = include_str!("invalid/edge-cases.srt");
    let data = data.replace("Line one\r\n\r\n", "Line one\r\n");
    let srt = Srt::try_parse(&data).unwrap();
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
                1_005,
                3_000,
                "<font color=\"#ffe36e\">Ticket</font> {\\an8}number?"
            ),
            (2, 3_400, 4_600, "42"),
            (3, 5_000, 7_000, "Line one\r\nline after a blank line"),
            (4, 7_200, 9_000, "No blank line before this cue's number."),
            (5, 3_723_450, 3_725_900, "A cue after the one-hour mark."),
        ],
        subtitles[..]
    );
}
