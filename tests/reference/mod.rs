//! A simple implementation of parsing and serializing, one line at a time.
//!
//! The library is optimized for speed, which makes mistakes harder to spot. Both
//! the tests and the fuzz targets check that it behaves exactly like this does.

use skrt::{Srt, SrtError, Timestamp};
use std::fmt::Write;

/// A sequence number, start, end and text.
pub type Subtitle<'a> = (usize, Timestamp, Timestamp, &'a str);
type Result<T> = std::result::Result<T, SrtError>;

pub fn parse(mut srt: &str) -> Result<Vec<Subtitle<'_>>> {
    let mut subtitles = Vec::new();

    let original = srt;
    let pos = |remaining: &str| original.len() - remaining.len();

    (srt, _) = skip_blank_lines(strip_prefix_bom(srt));
    while !srt.is_empty() {
        // sequence number
        let end = srt
            .find(|c: char| !c.is_ascii_digit())
            .filter(|&end| srt[end..].starts_with([' ', '\t', '\r', '\n']))
            .ok_or(SrtError::InvalidSequenceNumber { position: pos(srt) })?;
        let seq = srt[..end]
            .parse()
            .map_err(|_| SrtError::InvalidSequenceNumber { position: pos(srt) })?;
        srt = &srt[end..];
        let discard = newline_discard(srt, pos(srt))?;
        srt = &srt[discard..];

        // time start
        let start_time = parse_time(srt, pos(srt))?;
        srt = &srt[12..];

        // time separator
        let b = srt.as_bytes();
        if b.len() < 5 {
            return Err(SrtError::UnexpectedEof);
        }
        if !matches!(&b[0..5], b" --> ") {
            return Err(SrtError::ExpectedTimeSeparator { position: pos(srt) });
        }
        srt = &srt[5..];

        // time end
        let end_time = parse_time(srt, pos(srt))?;
        srt = &srt[12..];
        let discard = newline_discard(srt, pos(srt))?;
        srt = &srt[discard..];

        // text, along with the blank lines after it
        let (text, rest) = split_text(srt);
        srt = rest;

        subtitles.push((seq, start_time, end_time, text));
    }

    Ok(subtitles)
}

pub fn serialize(srt: &Srt<'_>) -> String {
    let mut s = String::new();

    for subtitle in srt {
        let _ = writeln!(&mut s, "{}", subtitle.seq());
        let _ = writeln!(&mut s, "{} --> {}", subtitle.start(), subtitle.end());
        push_text(&mut s, subtitle.text());
        s.push_str("\n\n");
    }

    s
}

fn parse_time(s: &str, position: usize) -> Result<Timestamp> {
    let b = s.as_bytes();
    if b.len() < 12 {
        return Err(SrtError::UnexpectedEof);
    }

    let mut valid = b[0].is_ascii_digit();
    valid &= b[1].is_ascii_digit();
    valid &= matches!(b[2], b':');
    valid &= matches!(b[3], b'0'..=b'5');
    valid &= b[4].is_ascii_digit();
    valid &= matches!(b[5], b':');
    valid &= matches!(b[6], b'0'..=b'5');
    valid &= b[7].is_ascii_digit();
    valid &= matches!(b[8], b',');
    valid &= b[9].is_ascii_digit();
    valid &= b[10].is_ascii_digit();
    valid &= b[11].is_ascii_digit();
    if !valid {
        return Err(SrtError::InvalidTimestamp { position });
    }

    // every position read here was checked to be an ASCII digit above
    let digit = |i: usize| u64::from(b[i] - b'0');
    let hours = digit(0) * 10 + digit(1);
    let minutes = hours * 60 + digit(3) * 10 + digit(4);
    let seconds = minutes * 60 + digit(6) * 10 + digit(7);
    Timestamp::from_millis(seconds * 1000 + digit(9) * 100 + digit(10) * 10 + digit(11))
}

fn newline_discard(s: &str, position: usize) -> Result<usize> {
    let mut discard = 0;
    let mut it = s.chars();
    while let Some(c) = it.next() {
        match c {
            ' ' | '\t' => discard += 1,
            '\r' => {
                if let Some('\n') = it.next() {
                    discard += 2;
                    break;
                }
                return Err(SrtError::ExpectedNewline {
                    position: position + discard,
                });
            }
            '\n' => {
                discard += 1;
                break;
            }
            _ => {
                return Err(SrtError::ExpectedNewline {
                    position: position + discard,
                });
            }
        }
    }
    Ok(discard)
}

fn strip_prefix_bom(s: &str) -> &str {
    s.strip_prefix("\u{feff}").unwrap_or(s)
}

/// Splits `s` after its first line, dropping the line ending.
///
/// Every trailing CR is dropped, not just the one in a CRLF. If text could end
/// with a CR, serializing it would turn that into part of a CRLF.
fn split_line(s: &str) -> (&str, &str) {
    // lines are short enough for this to be faster than `split_once`
    let (line, rest) = match s.bytes().position(|b| b == b'\n') {
        Some(end) => (&s[..end], &s[end + 1..]),
        None => (s, ""),
    };
    (line.trim_end_matches('\r'), rest)
}

fn is_blank(line: &str) -> bool {
    line.bytes().all(|b| matches!(b, b' ' | b'\t'))
}

/// Skips leading blank lines, returning the remaining input and whether any of
/// the skipped lines was empty, as opposed to containing only whitespace.
fn skip_blank_lines(mut s: &str) -> (&str, bool) {
    let mut found_empty = false;
    while s.starts_with([' ', '\t', '\r', '\n']) {
        // only look at the start of the line, since most lines aren't blank
        let end = s.trim_start_matches([' ', '\t']).trim_start_matches('\r');
        let rest = match end.strip_prefix('\n') {
            Some(rest) => rest,
            None if end.is_empty() => end,
            None => break,
        };
        found_empty |= s.starts_with(['\r', '\n']);
        s = rest;
    }
    (s, found_empty)
}

/// Returns whether `line` resembles a pair of timestamps.
///
/// This is deliberately loose, so that a malformed subtitle is reported as an
/// error instead of being taken for the previous one's text.
fn resembles_timestamps(line: &str) -> bool {
    line.starts_with(|c: char| c.is_ascii_digit()) && line.contains("->")
}

/// Splits `s`, the input following a timestamp line, into the subtitle's text
/// and the input following the blank lines that end it.
///
/// An empty line after some text always ends it. Other blank lines are
/// ambiguous, and end the text only if a subtitle or the end of input follows:
/// - An empty line before any text may be stray, and is skipped.
/// - A line of only whitespace may be a way to display an empty line, and is
///   kept as part of the text.
fn split_text(s: &str) -> (&str, &str) {
    let (mut remaining, found_empty) = skip_blank_lines(s);
    let text = if found_empty { remaining } else { s };

    // Ambiguous blank lines turn out to have ended the text if either of the two
    // lines after them, a sequence number and timestamps, resembles the latter.
    let mut end = 0;
    let mut after = remaining;
    let mut undecided_lines = if remaining.len() < s.len() { 2 } else { 0 };

    while !remaining.is_empty() {
        let (line, rest) = split_line(remaining);
        if undecided_lines > 0 {
            if resembles_timestamps(line) {
                return (&text[..end], after);
            }
            undecided_lines -= 1;
        }

        let line_end = text.len() - remaining.len() + line.len();
        let (next, found_empty) = skip_blank_lines(rest);
        if found_empty || next.is_empty() {
            return (&text[..line_end], next);
        }
        if next.len() < rest.len() {
            (end, after, undecided_lines) = (line_end, next, 2);
        }
        remaining = next;
    }

    ("", remaining)
}

/// Appends subtitle text to `out`, removing all blank lines if any of them would
/// end the subtitle early.
fn push_text(out: &mut String, text: &str) {
    let (parsed, rest) = split_text(text);
    if rest.is_empty() {
        out.push_str(parsed);
        return;
    }

    let mut separator = "";
    let mut remaining = text;
    while !remaining.is_empty() {
        let (line, rest) = split_line(remaining);
        if !is_blank(line) {
            out.push_str(separator);
            out.push_str(line);
            separator = "\n";
        }
        remaining = rest;
    }
}
