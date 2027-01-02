//! Describes errors in more detail than the parser reports them.
//!
//! The parser only reports which part of a subtitle is invalid, since anything more
//! would slow it down. This looks at that part again to find out what's wrong.

use crate::{SrtError, parse::MAX_WHITESPACE_LINES};

/// How much of a line to show before and after an error, in characters.
const MAX_CONTEXT: usize = 60;

/// What's wrong, and how far that is from the position that the parser reported.
///
/// It's always on the same line.
type Problem = (usize, String);

/// See [`SrtError::describe`].
pub(crate) fn describe(error: &SrtError, input: &str) -> String {
    let position = match error {
        SrtError::UnexpectedEof => Some(input.len()),
        _ => error.position(),
    };
    // it may not have a position, or not be from parsing this input
    let Some((before, rest)) = position.and_then(|i| input.split_at_checked(i)) else {
        return error.to_string();
    };

    let problem = match error {
        SrtError::UnexpectedEof => Some(explain_eof(before)),
        SrtError::InvalidSequenceNumber { .. } => Some(explain_sequence_number(before, rest)),
        SrtError::InvalidTimestamp { .. } => explain_timestamp(before, rest),
        SrtError::InvalidCoordinates { .. } => explain_coordinates(rest),
        SrtError::ExpectedTimeSeparator { .. } => Some(explain_time_separator(rest)),
        SrtError::ExpectedNewline { .. } => Some(explain_newline(before, rest)),
        SrtError::TimestampOutOfRange
        | SrtError::TimestampOverflow
        | SrtError::NegativeTimestamp => None,
    };
    let (offset, reason) = problem.map_or((0, None), |(offset, reason)| (offset, Some(reason)));

    // the line that it's on, without a BOM, which editors don't show either
    let mut start = before.len() - last_line(before).len();
    if start == 0 && input.starts_with(BOM) {
        start = BOM.len_utf8();
    }
    let line = first_line(&input[start..]);
    let position = (before.len() + offset).saturating_sub(start);
    let (left, right) = line.split_at(position.min(line.len()));

    let number = before.matches('\n').count() + 1;
    let column = left.chars().count() + 1;
    let mut description = format!("line {number}, column {column}: {}", error.message());
    if let Some(reason) = reason {
        description.push_str(": ");
        description.push_str(&reason);
    }
    if !is_blank(line) {
        description.push_str(&excerpt(left, right));
    }
    description
}

/// Returns two lines that show an error which is between `left` and `right`.
fn excerpt(left: &str, right: &str) -> String {
    let skipped = left.chars().count().saturating_sub(MAX_CONTEXT);
    let ellipsis = |is_cut_off| if is_cut_off { "…" } else { "" };
    let left = format!(
        "{}{}",
        ellipsis(skipped > 0),
        escape(left.chars().skip(skipped))
    );
    let is_cut_off = right.chars().nth(MAX_CONTEXT).is_some();
    let right = escape(right.chars().take(MAX_CONTEXT));

    let indentation = " ".repeat(left.chars().count());
    format!(
        "\n  {left}{right}{}\n  {indentation}^",
        ellipsis(is_cut_off)
    )
}

/// Escapes characters that are invisible, or that could mess up a terminal.
fn escape(chars: impl Iterator<Item = char>) -> String {
    let mut escaped = String::new();
    for c in chars {
        let is_invisible = c.is_control()
            || (c.is_whitespace() && c != ' ')
            || matches!(
                c,
                '\u{200b}' | '\u{200e}' | '\u{200f}' | '\u{202a}'..='\u{202e}' | '\u{2060}'..='\u{206f}' | BOM
            );
        if is_invisible {
            escaped.extend(c.escape_debug());
        } else {
            escaped.push(c);
        }
    }
    escaped
}

/// Explains why `input` ended too early.
fn explain_eof(input: &str) -> Problem {
    // this can only happen within a sequence number, timestamps, coordinates, or
    // between them
    let input = input.trim_start_matches(BOM).trim_end_matches(WHITESPACE);
    let line = last_line(input);
    let above = &input[..input.len() - line.len()];
    let line_above = first_line(last_line(above.strip_suffix('\n').unwrap_or(above)));
    let is_number = count_digits(line) == line.len() && is_blank(line_above);
    let reason = if is_number {
        "the timestamps are missing"
    } else if line.contains('X') {
        "the coordinates are incomplete"
    } else {
        "the timestamps are incomplete"
    };
    (0, reason.into())
}

fn explain_sequence_number(before: &str, rest: &str) -> Problem {
    let contents = rest.trim_start_matches([' ', '\t']);
    let spaces = rest.len() - contents.len();
    if resembles_timestamps(contents) {
        let reason = if ends_with_next_number(before) {
            "there can't be a blank line between it and the timestamps"
        } else {
            "the number above these timestamps is missing"
        };
        return (spaces, reason.into());
    }

    let digits = count_digits(rest);
    let after = &rest[digits..];
    if let Some(reason) = explain_text_after_end(before, rest) {
        return (0, reason);
    }
    if digits > 0 {
        return if after.is_empty() || after.starts_with(WHITESPACE) {
            (0, "the number is too large".into())
        } else {
            let found = found(after);
            (digits, format!("only digits are allowed, but {found}"))
        };
    }
    if before.trim_start_matches(BOM).is_empty() && rest.starts_with("WEBVTT") {
        return (0, "this is a WebVTT file instead of an SRT file".into());
    }

    if spaces > 0 && count_digits(contents) > 0 {
        return (0, "there can't be any whitespace before it".into());
    }
    (spaces, format!("expected a digit, but {}", found(contents)))
}

/// Explains why `s` doesn't start with a valid timestamp.
///
/// Returns `None` if it does, in which case the error is from another input.
fn explain_timestamp(before: &str, s: &str) -> Option<Problem> {
    let problem = |offset, reason: &str| Some((offset, reason.to_owned()));
    if is_blank(first_line(s)) {
        return if last_line(before).is_empty() {
            problem(0, "expected timestamps, but this line is blank")
        } else {
            problem(0, "the end timestamp is missing")
        };
    }
    if s.starts_with([' ', '\t']) {
        return problem(0, "there can't be any extra whitespace before it");
    }
    if s.strip_prefix('-').is_some_and(|s| count_digits(s) > 0) {
        return problem(0, "it can't be negative");
    }

    let mut pos = 0;
    for field in ["hours", "minutes", "seconds"] {
        let digits = count_digits(&s[pos..]);
        let after = &s[pos + digits..];
        let is_too_large = s.as_bytes().get(pos).is_some_and(|&tens| tens >= b'6');
        match digits {
            0 => return Some((pos, format!("expected a digit, but {}", found(after)))),
            1 | 2 if field == "hours" => {}
            _ if field == "hours" => return problem(pos, "hours can't have more than 2 digits"),
            // if the input ends after the first digit, the second one isn't the problem
            1 if is_too_large && after.is_empty() => {
                return Some((pos, format!("{field} must be below 60")));
            }
            1 if after.starts_with(char::is_alphabetic) => {
                return Some((pos + 1, format!("expected a digit, but {}", found(after))));
            }
            2 if is_too_large => return Some((pos, format!("{field} must be below 60"))),
            2 => {}
            _ => return Some((pos, format!("{field} must have 2 digits"))),
        }
        pos += digits;

        let (separators, expected): (&[char], _) = match field {
            "seconds" => (&[',', '.'], "',' or '.'"),
            _ => (&[':'], "':'"),
        };
        if !after.starts_with(separators) {
            return match field {
                "minutes" if is_after_timestamp(after) || after.starts_with([',', '.']) => {
                    problem(pos, "it must have hours, minutes and seconds")
                }
                "seconds" if is_after_timestamp(after) => {
                    problem(pos, "the milliseconds are missing")
                }
                _ => {
                    let found = found(after);
                    let reason = format!("expected {expected} after the {field}, but {found}");
                    Some((pos, reason))
                }
            };
        }
        pos += 1;
    }

    let milliseconds = &s[pos..];
    if count_digits(milliseconds) > 0 {
        None
    } else if is_after_timestamp(milliseconds) {
        problem(pos, "the milliseconds are missing")
    } else {
        let found = found(milliseconds);
        Some((pos, format!("expected a digit, but {found}")))
    }
}

/// Explains why `s` doesn't start with valid coordinates.
///
/// Returns `None` if it does, in which case the error is from another input.
fn explain_coordinates(s: &str) -> Option<Problem> {
    let mut pos = 0;
    for name in ["X1:", "X2:", "Y1:", "Y2:"] {
        let after = s[pos..].trim_start_matches([' ', '\t']);
        let has_space = s.len() - after.len() > pos;
        if pos > 0 && !has_space && !is_at_line_end(after) {
            return Some((pos, format!("expected a space, but {}", found(after))));
        }
        pos = s.len() - after.len();
        let Some(number) = after.strip_prefix(name) else {
            // the names are similar, so the first character isn't enough
            let end = after.find(WHITESPACE).unwrap_or(after.len());
            let word = &after[..end];
            let found = match word.split_inclusive(':').next() {
                Some(name) => format!("found '{}'", shorten(name)),
                None => found(after),
            };
            return Some((pos, format!("expected '{name}', but {found}")));
        };
        pos += name.len();

        let digits = count_digits(number);
        if number.starts_with('-') && count_digits(&number[1..]) > 0 {
            return Some((pos, "they can't be negative".into()));
        }
        if digits == 0 {
            return Some((pos, format!("expected a digit, but {}", found(number))));
        }
        if number[..digits].parse::<u32>().is_err() {
            return Some((pos, "the number is too large".into()));
        }
        pos += digits;
    }
    None
}

/// Explains why `s`, which follows a start timestamp, isn't an arrow.
fn explain_time_separator(s: &str) -> Problem {
    if count_digits(s) > 0 {
        return (0, TOO_MANY_MILLISECONDS.into());
    }
    let line = first_line(s);
    if matches!(line.trim_matches([' ', '\t']), "" | "-->") {
        return (0, "the end timestamp is missing".into());
    }

    let end = line.find(|c: char| c.is_ascii_digit());
    let found = &line[..end.unwrap_or(line.len())];
    (0, format!("found '{}' instead", shorten(found)))
}

/// Explains why the line doesn't end between `before` and `rest`.
fn explain_newline(before: &str, rest: &str) -> Problem {
    let line = last_line(before);
    let reason = if rest.starts_with('\r') {
        "found a CR without an LF after it".into()
    } else if !line.contains("-->") {
        if resembles_timestamps(rest) {
            "the timestamps must be on the next line".into()
        } else {
            let before = &before[..before.len() - line.len()];
            explain_text_after_end(before, rest)
                .unwrap_or_else(|| format!("{} after the number", found(rest)))
        }
    } else if count_digits(rest) > 0 && line.ends_with(|c: char| c.is_ascii_digit()) {
        TOO_MANY_MILLISECONDS.into()
    } else {
        let previous = if line.contains("X1:") {
            "coordinates"
        } else {
            "timestamps"
        };
        format!("{} after the {previous}", found(rest))
    };
    (0, reason)
}

const BOM: char = '\u{feff}';
const WHITESPACE: [char; 4] = [' ', '\t', '\r', '\n'];
const TOO_MANY_MILLISECONDS: &str = "milliseconds can't have more than 3 digits";

/// Returns the start of `s`, escaped.
fn shorten(s: &str) -> String {
    let ellipsis = if s.chars().nth(20).is_some() {
        "…"
    } else {
        ""
    };
    escape(s.chars().take(20)) + ellipsis
}

/// Returns what's at the start of `rest`, as a part of a sentence.
fn found(rest: &str) -> String {
    match rest.chars().next() {
        Some(c) if !is_at_line_end(rest) => format!("found {c:?}"),
        _ => "the line ends here".into(),
    }
}

/// Returns whether the last line of `before` that isn't blank is the number that
/// follows the previous subtitle's.
///
/// The parser takes it for text if there's no blank line before it. Any other number
/// most likely is text.
fn ends_with_next_number(before: &str) -> bool {
    let parse_number = |line: &str| {
        let line = line.trim_end_matches(WHITESPACE);
        let is_number = count_digits(line) == line.len();
        is_number.then(|| line.parse::<usize>().ok()).flatten()
    };
    let before = before.trim_start_matches(BOM).trim_end_matches(WHITESPACE);
    let mut lines = before.rsplit('\n');
    let last = lines.next().and_then(parse_number);

    let mut lines = lines.skip_while(|line| !(line.contains("-->") && resembles_timestamps(line)));
    let previous = lines.nth(1).and_then(parse_number);
    previous.is_some_and(|n| last.is_some() && n.checked_add(1) == last)
}

/// Explains an invalid sequence number, if it looks like it's meant to be text.
///
/// `before` is everything before its line, and `rest` is the rest of the input.
fn explain_text_after_end(before: &str, rest: &str) -> Option<String> {
    let is_first = before
        .trim_start_matches(BOM)
        .trim_matches(WHITESPACE)
        .is_empty();
    let (line, next) = rest.split_once('\n').unwrap_or((rest, ""));
    let next = first_line(next);
    if is_first || line.contains("-->") || next.contains("-->") || resembles_timestamps(next) {
        return None;
    }

    // only these end the text if what's after them isn't a valid subtitle
    let mut blank_lines = before
        .split('\n')
        .rev()
        .skip(1)
        .map(|line| line.trim_end_matches('\r'))
        .take_while(|line| is_blank(line));
    let end = if blank_lines.any(str::is_empty) {
        "an empty line"
    } else {
        &format!("more than {MAX_WHITESPACE_LINES} lines with only spaces or tabs")
    };
    Some(format!(
        "{end} ended the text above, so this must be the next subtitle"
    ))
}

/// Returns whether the first line of `s` starts like a timestamp, and isn't just the
/// time of day.
fn resembles_timestamps(s: &str) -> bool {
    let line = first_line(s);
    let mut fields = line.split(':');
    let (Some(hours), Some(minutes)) = (fields.next(), fields.next()) else {
        return false;
    };
    let is_number = |s: &str| !s.is_empty() && count_digits(s) == s.len();
    let has_seconds = is_number(minutes) && fields.next().is_some();
    is_number(hours) && count_digits(minutes) > 0 && (has_seconds || line.contains("-->"))
}

/// Returns how many ASCII digits `s` starts with.
fn count_digits(s: &str) -> usize {
    s.bytes().take_while(u8::is_ascii_digit).count()
}

fn is_blank(line: &str) -> bool {
    line.trim_matches([' ', '\t']).is_empty()
}

/// Returns whether an arrow, coordinates or the end of the line follows, as opposed
/// to more of a malformed timestamp.
fn is_after_timestamp(s: &str) -> bool {
    let s = s.trim_start_matches([' ', '\t']);
    s.starts_with('-') || s.starts_with("X1:") || is_at_line_end(s)
}

fn is_at_line_end(s: &str) -> bool {
    let s = s.trim_start_matches('\r');
    s.is_empty() || s.starts_with('\n')
}

/// Returns the first line of `s` without its line ending.
fn first_line(s: &str) -> &str {
    let line = s.split_once('\n').map_or(s, |(line, _)| line);
    line.trim_end_matches('\r')
}

/// Returns everything after the last LF in `s`.
fn last_line(s: &str) -> &str {
    s.rsplit_once('\n').map_or(s, |(_, line)| line)
}

#[cfg(test)]
mod tests {
    use crate::{Srt, SrtError, Timestamp};

    // the messages themselves are checked for the files in `tests/invalid`

    #[test]
    fn errors_without_a_position() {
        let err = Timestamp::from_millis(u64::MAX).unwrap_err();
        assert_eq!(err.to_string(), err.describe("1\n"));
    }

    #[test]
    fn errors_from_another_input() {
        // there's nothing useful to say about these, but they must not panic
        let inputs = [
            "",
            "\n",
            "\r",
            "\u{feff}",
            "\u{feff}1\n",
            "é\u{feff}é\né",
            "1\n00:00:00,000 --> 00:00:01,000\nA\n",
            "1\n00:00:00,000 --> 00:00:01,000 X1:1 X2:2 Y1:3 Y2:4\nA\n",
            "a\r\r\n\r\r",
        ];
        for input in inputs {
            for position in 0..40 {
                for err in [
                    SrtError::UnexpectedEof,
                    SrtError::InvalidSequenceNumber { position },
                    SrtError::InvalidTimestamp { position },
                    SrtError::InvalidCoordinates { position },
                    SrtError::ExpectedTimeSeparator { position },
                    SrtError::ExpectedNewline { position },
                ] {
                    let description = err.describe(input);
                    assert!(description.contains(err.message()), "{description}");
                }
            }
        }
    }

    #[test]
    fn columns_count_characters() {
        // the parser never reports these, since only text can contain such characters
        for (input, position, expected) in [
            ("日本é!", 8, "line 1, column 4: "),
            ("1\né日本\n", 7, "line 2, column 3: "),
            ("\u{feff}日本\n", 6, "line 1, column 2: "),
        ] {
            let description = SrtError::InvalidSequenceNumber { position }.describe(input);
            assert!(description.starts_with(expected), "{description}");
            let columns = expected.split(' ').nth(3).unwrap();
            let column: usize = columns.trim_end_matches(':').parse().unwrap();
            let caret = description.lines().last().unwrap();
            assert_eq!(format!("{}^", " ".repeat(2 + column - 1)), caret);
        }
    }

    #[test]
    fn long_lines_are_cut_off() {
        let data = format!("1\n{}", "é".repeat(1_000_000));
        let description = Srt::try_parse(&data).unwrap_err().describe(&data);
        assert!(description.chars().count() < 300, "{description}");
    }
}
