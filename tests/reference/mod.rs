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
        let end = srt.find(|c: char| !c.is_ascii_digit()).unwrap_or(srt.len());
        if !srt[end..].is_empty() && !srt[end..].starts_with([' ', '\t', '\r', '\n']) {
            return Err(SrtError::InvalidSequenceNumber { position: pos(srt) });
        }
        let seq = srt[..end]
            .parse()
            .map_err(|_| SrtError::InvalidSequenceNumber { position: pos(srt) })?;
        srt = &srt[end..];
        let discard = newline_discard(srt, pos(srt))?;
        srt = &srt[discard..];

        // time start
        let (start_time, len) = parse_time(srt, pos(srt))?;
        srt = &srt[len..];

        // time separator
        if srt.len() < 5 && " --> ".starts_with(srt) {
            return Err(SrtError::UnexpectedEof);
        }
        if !srt.starts_with(" --> ") {
            return Err(SrtError::ExpectedTimeSeparator { position: pos(srt) });
        }
        srt = &srt[5..];

        // time end
        let (end_time, len) = parse_time(srt, pos(srt))?;
        srt = &srt[len..];
        let discard = newline_discard(srt, pos(srt))?;
        srt = &srt[discard..];

        // text, along with the blank lines after it
        let (text, rest) = split_text(srt);
        srt = rest;

        subtitles.push((seq, start_time, end_time, text));
    }

    Ok(subtitles)
}

/// Converts what the library returned into what [`parse`] returns.
pub fn fields<'a>(parsed: &'a Result<Srt<'_>>) -> Result<Vec<Subtitle<'a>>> {
    let srt = parsed.as_ref().map_err(Clone::clone)?;
    let fields = srt.iter().map(|s| (s.seq(), s.start(), s.end(), s.text()));
    Ok(fields.collect())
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

/// Parses the timestamp that `s` starts with, returning it and its length.
fn parse_time(s: &str, position: usize) -> Result<(Timestamp, usize)> {
    // the highest value of each digit, for both lengths of the hours
    let is_incomplete = ["99:59:59,9", "9:59:59,9"].iter().any(|highest| {
        let is_allowed = |(c, highest)| match highest {
            b'0'..=b'9' => (b'0'..=highest).contains(&c),
            b',' => c == b',' || c == b'.',
            _ => c == highest,
        };
        s.len() < highest.len() && s.bytes().zip(highest.bytes()).all(is_allowed)
    });
    parse_valid_time(s).ok_or(if is_incomplete {
        SrtError::UnexpectedEof
    } else {
        SrtError::InvalidTimestamp { position }
    })
}

fn parse_valid_time(s: &str) -> Option<(Timestamp, usize)> {
    let (hours, rest) = s.split_once(':')?;
    let (minutes, rest) = rest.split_once(':')?;
    let (seconds, rest) = rest.split_once([',', '.'])?;
    // anything after the third digit isn't a part of the timestamp
    let digits = rest.bytes().take(3).take_while(u8::is_ascii_digit).count();
    let fraction = &rest[..digits];

    let number = |s: &str, lengths: std::ops::RangeInclusive<usize>| {
        let valid = lengths.contains(&s.len()) && s.bytes().all(|b| b.is_ascii_digit());
        valid.then(|| s.parse::<u64>().unwrap())
    };
    let hours = number(hours, 1..=2)?;
    let minutes = number(minutes, 2..=2).filter(|&n| n < 60)?;
    let seconds = number(seconds, 2..=2).filter(|&n| n < 60)?;
    // it's a decimal fraction, so a single digit stands for tenths of a second
    let millis = number(fraction, 1..=3)? * [100, 10, 1][digits - 1];

    let time = Timestamp::from_millis(((hours * 60 + minutes) * 60 + seconds) * 1000 + millis);
    Some((time.unwrap(), s.len() - rest.len() + digits))
}

/// Returns how much to skip to get to the next line, if the rest of this one is blank.
fn newline_discard(s: &str, position: usize) -> Result<usize> {
    let (line, rest) = s.split_once('\n').unwrap_or((s, ""));
    let end = line.trim_end_matches('\r').trim_start_matches([' ', '\t']);
    if end.is_empty() {
        return Ok(s.len() - rest.len());
    }
    // the whitespace is fine, but what's after it isn't
    let whitespace = line.len() - line.trim_start_matches([' ', '\t']).len();
    Err(SrtError::ExpectedNewline {
        position: position + whitespace,
    })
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

fn is_number(line: &str) -> bool {
    let digits = line.trim_end_matches([' ', '\t']);
    !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit())
}

/// Returns whether two lines resemble a sequence number and timestamps.
///
/// Like [`resembles_timestamps`], this is deliberately loose.
fn resembles_header(number: &str, timestamps: &str) -> bool {
    let has_hours = timestamps
        .split_once(':')
        .is_some_and(|(hours, _)| is_number(hours) && !hours.ends_with([' ', '\t']));
    is_number(number) && (has_hours || timestamps.contains("->"))
}

/// Returns whether two lines are the sequence number and timestamps of a subtitle.
fn is_header(number: &str, timestamps: &str) -> bool {
    let is_valid_number = is_number(number) && number.trim_end().parse::<usize>().is_ok();
    let valid_timestamps = || {
        let (_, len) = parse_valid_time(timestamps)?;
        let rest = timestamps[len..].strip_prefix(" --> ")?;
        let (_, len) = parse_valid_time(rest)?;
        Some(is_blank(&rest[len..]))
    };
    is_valid_number && valid_timestamps() == Some(true)
}

/// Splits `s`, the input following a timestamp line, into the subtitle's text
/// and the input following the blank lines that end it.
///
/// Blank lines end the text only if the end of input follows, or anything that
/// resembles another subtitle. Otherwise they're kept as part of it, except that an
/// empty line before any text is skipped. Another subtitle also ends the text
/// without a blank line before it, but only if its sequence number and timestamps
/// are valid.
fn split_text(s: &str) -> (&str, &str) {
    let (first, found_empty) = skip_blank_lines(s);
    let text = if found_empty { first } else { s };

    // the end of the last line that isn't blank
    let mut end = 0;
    // where the text ended and the input continued at the last blank lines
    let (mut blank_end, mut after) = (0, first);
    // how many lines there were since then
    let mut lines = if first.len() < s.len() { 0 } else { 2 };
    // the previous line, where it starts, and the end of the text before it
    let mut previous = ("", s, 0);

    let mut remaining = first;
    while !remaining.is_empty() {
        let (line, rest) = split_line(remaining);
        let next_line = split_line(rest).0;
        if (lines < 2 && resembles_timestamps(line))
            || (lines == 0 && resembles_header(line, next_line))
        {
            return (&text[..blank_end], after);
        }
        if is_header(previous.0, line) {
            return (&text[..previous.2], previous.1);
        }
        previous = (line, remaining, end);
        end = text.len() - remaining.len() + line.len();
        lines += 1;

        (remaining, _) = skip_blank_lines(rest);
        if remaining.len() < rest.len() {
            (blank_end, after, lines) = (end, remaining, 0);
            previous.0 = "";
        }
    }

    (&text[..end], remaining)
}

/// Appends subtitle text to `out`.
///
/// If it contains any empty lines, or anything that would end the subtitle early,
/// this removes all blank lines, and adds a space before each sequence number that
/// would still start another subtitle.
fn push_text(out: &mut String, text: &str) {
    let (parsed, rest) = split_text(text);
    let mut complete_lines = text
        .split_inclusive('\n')
        .filter(|line| line.ends_with('\n'));
    let has_empty_line = complete_lines.any(|line| split_line(line).0.is_empty());
    if rest.is_empty() && !has_empty_line {
        out.push_str(parsed);
        return;
    }

    let lines = text.split('\n').map(|line| line.trim_end_matches('\r'));
    let lines: Vec<_> = lines.filter(|line| !is_blank(line)).collect();
    for (i, line) in lines.iter().enumerate() {
        if i > 0 {
            out.push('\n');
        }
        if lines.get(i + 1).is_some_and(|next| is_header(line, next)) {
            out.push(' ');
        }
        out.push_str(line);
    }
}
