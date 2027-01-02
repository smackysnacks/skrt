//! Parsing.
//!
//! This first finds the places where a subtitle's text may end, which doesn't
//! depend on where each subtitle starts. That's what allows the CPU to work on
//! several subtitles at once.
//!
//! Subtitles in the most common form are then parsed by [`common_subtitle`]. It
//! leaves anything unusual to [`any_subtitle`].
//!
//! [`common_subtitle`] assumes that an empty line always ends the text. That's wrong
//! if no subtitle follows, which looks like an error when parsing the next one. So
//! if there are any, everything is parsed again by [`any_subtitle`] alone, which
//! doesn't assume anything.

use crate::{
    Result, Srt, SrtError, Subtitle, Timestamp,
    ops::{Classes, Ops},
};

#[inline(always)]
pub(crate) fn parse<O: Ops>(ops: O, srt: &str) -> Result<Srt<'_>> {
    if let Some(subtitles) = common_subtitles(ops, srt) {
        return Ok(Srt { subtitles });
    }
    ops.outlined(
        #[inline(always)]
        || any_subtitles(ops, srt),
    )
}

/// Parses all subtitles, or returns `None` if [`any_subtitles`] has to.
#[inline(always)]
fn common_subtitles<O: Ops>(ops: O, srt: &str) -> Option<Vec<Subtitle<'_>>> {
    let b = srt.as_bytes();
    let mut subtitles = Vec::new();
    // the start of the next subtitle
    let mut pos = first_subtitle(srt);

    let mut ends = PossibleEnds::new();
    while let Some(batch) = ends.next_batch(ops, b, pos) {
        let last = batch.last().copied().unwrap_or(0);
        for &end in batch {
            // this also skips the arrow between the subtitle's own timestamps
            if end < pos + COMMON_ARROW_END {
                if last < pos {
                    break;
                }
                continue;
            }

            let subtitle;
            (subtitle, pos) = match common_subtitle(ops, srt, pos, end) {
                Some(parsed) => parsed,
                None => ops
                    .outlined(
                        #[inline(always)]
                        || any_subtitle(ops, srt, pos),
                    )
                    .ok()?,
            };
            if subtitles.len() == subtitles.capacity() {
                reserve(&mut subtitles, pos, srt.len());
            }
            subtitles.push(subtitle);
        }
    }

    // the last subtitle doesn't have to be followed by a blank line
    while pos < srt.len() {
        let subtitle;
        (subtitle, pos) = ops
            .outlined(
                #[inline(always)]
                || any_subtitle(ops, srt, pos),
            )
            .ok()?;
        subtitles.push(subtitle);
    }

    Some(subtitles)
}

/// Parses all subtitles, without assuming that they're in the most common form.
#[inline(always)]
fn any_subtitles<O: Ops>(ops: O, srt: &str) -> Result<Srt<'_>> {
    let mut subtitles = Vec::new();
    let mut pos = first_subtitle(srt);
    while pos < srt.len() {
        let subtitle;
        (subtitle, pos) = any_subtitle(ops, srt, pos)?;
        subtitles.push(subtitle);
    }
    Ok(Srt { subtitles })
}

/// Returns the position of the first subtitle, after any BOM and blank lines.
fn first_subtitle(srt: &str) -> usize {
    let bom = if srt.starts_with('\u{feff}') { 3 } else { 0 };
    skip_blank_lines(srt.as_bytes(), bom)
}

/// Makes room for more subtitles, assuming that the remaining ones are about as
/// long as the previous ones.
///
/// That may be far too many, so this is limited by how many there were so far. It
/// also isn't a reason to fail if there's not enough memory for them.
#[cold]
#[inline(never)]
fn reserve(subtitles: &mut Vec<Subtitle<'_>>, pos: usize, len: usize) {
    // subtitles are never this short, but dividing by zero would panic
    let average = (pos / (subtitles.len() + 1)).max(1);
    let remaining = (len - pos) / average + 2;
    let _ = subtitles.try_reserve(remaining.min(16 * subtitles.len()).max(4));
}

/// The most bytes that precede the end of the arrow between the timestamps of a
/// subtitle in the most common form. That's less than what precedes its text.
const COMMON_ARROW_END: usize = 7 + 2 + "00:00:00,000 -->".len();

/// How many possible ends to find at a time, at least.
const BATCH: usize = 192;

/// Finds the only places that may show where a subtitle's text ends:
/// - An LF that's followed by a space or control character, since the next line may
///   be blank.
/// - The start of a `->`, since it may be between the timestamps of a subtitle that
///   doesn't have a blank line before it.
struct PossibleEnds {
    /// Everything before this was searched.
    searched: usize,
    /// This has room for another block when there's almost a whole batch.
    positions: [usize; BATCH + 64],
}

impl PossibleEnds {
    fn new() -> Self {
        PossibleEnds {
            searched: 0,
            positions: [0; BATCH + 64],
        }
    }

    /// Returns the next positions in `b`, or `None` if all of it was searched.
    ///
    /// This may leave out positions before `start`, but doesn't have to. The last
    /// position may also be included twice, since avoiding that is slower.
    #[inline(always)]
    fn next_batch<O: Ops>(&mut self, ops: O, b: &[u8], start: usize) -> Option<&[usize]> {
        let mut searched = self.searched.max(start);
        if searched >= b.len() {
            return None;
        }

        let mut len = 0;
        while len < BATCH {
            if let Some(window) = b[searched..].first_chunk() {
                len = self.add(len, searched, ops.possible_ends(window));
                searched += 64;
                continue;
            }

            // The rest is shorter than a window, so use one that overlaps with what was
            // already searched. The last byte isn't followed by anything, and can't be a
            // possible end.
            if let Some(window) = b.last_chunk::<65>() {
                let base = b.len() - window.len();
                let remaining = u64::MAX << (searched - base).min(63);
                len = self.add(len, base, ops.possible_ends(window) & remaining);
            } else {
                let mut window = [b'!'; 65];
                window[..b.len()].copy_from_slice(b);
                len = self.add(len, 0, ops.possible_ends(&window));
            }
            searched = b.len();
            break;
        }
        self.searched = searched;
        Some(&self.positions[..len])
    }

    /// Adds the position of each bit in `ends` after the first `len` positions, and
    /// returns how many there are now.
    #[inline(always)]
    fn add(&mut self, len: usize, base: usize, mut ends: u64) -> usize {
        let count = ends.count_ones() as usize;
        let slots: &mut [usize; 64] = self.positions[len..].first_chunk_mut().unwrap();
        // there are rarely more than 2, so always write that many to avoid a branch
        slots[0] = base + ends.trailing_zeros() as usize;
        ends &= ends.wrapping_sub(1);
        slots[1] = base + ends.trailing_zeros() as usize;
        if count > 2 {
            for slot in &mut slots[2..count] {
                ends &= ends.wrapping_sub(1);
                *slot = base + ends.trailing_zeros() as usize;
            }
        }
        len + count
    }
}

/// Parses the subtitle at `pos`, returning it and the position of the next one.
///
/// `end` is the first possible end after its timestamps. This returns `None` unless
/// the subtitle is in the most common form, with text that ends there.
#[inline(always)]
fn common_subtitle<O: Ops>(
    ops: O,
    srt: &str,
    pos: usize,
    end: usize,
) -> Option<(Subtitle<'_>, usize)> {
    let b = srt.as_bytes();
    // enough for everything that precedes the text
    let header: &[u8; 48] = b[pos..].first_chunk()?;
    let (seq, digits) = common_seq(header.first_chunk()?)?;
    let times = digits + line_ending(header, digits)?;
    let times_end = times + 29;
    let (start_time, end_time) = ops.parse_times(header[times..].first_chunk()?)?;

    let text_start = pos + times_end + line_ending(header, times_end)?;
    if end < text_start {
        return None;
    }
    // if this is the start of a `->` instead of an LF, there's no line ending after it
    let mut next = end + 1 + line_ending(b, end + 1)?;
    if b.get(next).is_some_and(|&b| b <= b' ') {
        next = skip_blank_lines(b, next);
    }
    let mut text_end = end;
    while text_end > text_start && b[text_end - 1] == b'\r' {
        text_end -= 1;
    }

    let subtitle = Subtitle {
        seq,
        start: start_time,
        end: end_time,
        text: srt[text_start..text_end].into(),
    };
    Some((subtitle, next))
}

/// Parses a sequence number of up to 7 digits, returning it and its length.
#[inline(always)]
fn common_seq(b: &[u8; 8]) -> Option<(usize, usize)> {
    // a digit XOR 0x30 is at most 9, so adding 6 doesn't carry into the high bits
    let digits = u64::from_le_bytes(*b) ^ 0x3030_3030_3030_3030;
    let other = (digits.wrapping_add(0x0606_0606_0606_0606) | digits) & 0xf0f0_f0f0_f0f0_f0f0;
    let count = other.trailing_zeros() as usize / 8;
    if count == 0 || count == 8 {
        return None;
    }

    // move the digits to the end, and combine each pair of them into one byte
    let seq = if count <= 4 {
        let n = (digits as u32) << (32 - 8 * count);
        let n = n.wrapping_mul(10).wrapping_add(n >> 8);
        (n & 0xff) * 100 + ((n >> 16) & 0xff)
    } else {
        let n = digits << (64 - 8 * count);
        let n = n.wrapping_mul(10).wrapping_add(n >> 8);
        // the products that matter end up in the high half
        let first_and_third = (n & 0x0000_00ff_0000_00ff).wrapping_mul(0x000f_4240_0000_0064);
        let others = ((n >> 16) & 0x0000_00ff_0000_00ff).wrapping_mul(0x0000_2710_0000_0001);
        (first_and_third.wrapping_add(others) >> 32) as u32
    };
    Some((seq as usize, count))
}

/// Returns the length of the line ending at `i`, if there is one.
#[inline(always)]
fn line_ending(b: &[u8], i: usize) -> Option<usize> {
    match b.get(i)? {
        b'\n' => Some(1),
        b'\r' if b.get(i + 1) == Some(&b'\n') => Some(2),
        _ => None,
    }
}

/// Parses the subtitle at `pos`, returning it and the position of the next one.
#[inline(always)]
fn any_subtitle<O: Ops>(ops: O, original: &str, pos: usize) -> Result<(Subtitle<'_>, usize)> {
    let mut srt = &original[pos..];
    let pos = |remaining: &str| original.len() - remaining.len();

    // sequence number
    let (seq, len) = parse_seq(srt.as_bytes())
        .filter(|&(_, len)| {
            matches!(
                srt.as_bytes().get(len),
                None | Some(b' ' | b'\t' | b'\r' | b'\n')
            )
        })
        .ok_or(SrtError::InvalidSequenceNumber { position: pos(srt) })?;
    srt = &srt[len..];
    let discard = newline_discard(srt, pos(srt))?;
    srt = &srt[discard..];

    // time start
    let (start, len) = parse_time(srt, pos(srt))?;
    srt = &srt[len..];

    // time separator
    srt = srt
        .strip_prefix(TIME_SEPARATOR)
        .ok_or(if TIME_SEPARATOR.starts_with(srt) {
            SrtError::UnexpectedEof
        } else {
            SrtError::ExpectedTimeSeparator { position: pos(srt) }
        })?;

    // time end
    let (end, len) = parse_time(srt, pos(srt))?;
    srt = &srt[len..];
    let discard = newline_discard(srt, pos(srt))?;
    srt = &srt[discard..];

    // text, along with the blank lines after it
    let text = find_text(ops, srt.as_bytes());
    let subtitle = Subtitle {
        seq,
        start,
        end,
        text: srt[text.start..text.end].into(),
    };
    Ok((subtitle, pos(srt) + text.next))
}

const TIME_SEPARATOR: &str = " --> ";

/// Parses the sequence number that `b` starts with, returning it and its length.
fn parse_seq(b: &[u8]) -> Option<(usize, usize)> {
    let len = b.iter().take_while(|b| b.is_ascii_digit()).count();
    let seq = b[..len].iter().try_fold(0_usize, |seq, b| {
        seq.checked_mul(10)?.checked_add(usize::from(b - b'0'))
    })?;
    (len > 0).then_some((seq, len))
}

/// Parses the timestamp that `s` starts with, returning it and its length.
fn parse_time(s: &str, position: usize) -> Result<(Timestamp, usize)> {
    parse_valid_time(s.as_bytes()).ok_or_else(|| {
        // the input ended too early if there's any way to complete the timestamp
        let is_incomplete = ["00:00:00,0", "0:00:00,0"].iter().any(|valid| {
            valid
                .get(s.len()..)
                .is_some_and(|rest| parse_valid_time(format!("{s}{rest}").as_bytes()).is_some())
        });
        if is_incomplete {
            SrtError::UnexpectedEof
        } else {
            SrtError::InvalidTimestamp { position }
        }
    })
}

/// Like [`parse_time`], without the reason why it's invalid.
fn parse_valid_time(b: &[u8]) -> Option<(Timestamp, usize)> {
    let digit = |i: usize| match b.get(i) {
        Some(b @ b'0'..=b'9') => Some(u16::from(b - b'0')),
        _ => None,
    };
    let below_60 = |i: usize| Some(digit(i).filter(|&n| n < 6)? * 10 + digit(i + 1)?);

    // the first digit of the hours may be missing
    let (hours, i) = match digit(1) {
        Some(ones) => (digit(0)? * 10 + ones, 2),
        None => (digit(0)?, 1),
    };
    let separators = (b.get(i)?, b.get(i + 3)?, b.get(i + 6)?);
    if !matches!(separators, (b':', b':', b',' | b'.')) {
        return None;
    }
    let minutes = below_60(i + 1)?;
    let seconds = below_60(i + 4)?;

    // this is a number rather than a decimal fraction, so leading zeros may be missing
    let mut len = i + 8;
    let mut milliseconds = digit(i + 7)?;
    while len < i + 10 {
        let Some(n) = digit(len) else { break };
        milliseconds = milliseconds * 10 + n;
        len += 1;
    }

    let time = Timestamp {
        hours,
        minutes,
        seconds,
        milliseconds,
    };
    Some((time, len))
}

/// Returns the length of the line ending that `s` starts with, along with any
/// whitespace before it. The end of the input counts as one too.
///
/// Like at the end of text, there may be any number of CRs.
fn newline_discard(s: &str, position: usize) -> Result<usize> {
    let line_ending = s.trim_start_matches([' ', '\t']);
    let rest = line_ending.trim_start_matches('\r');
    if let Some(rest) = rest.strip_prefix('\n') {
        Ok(s.len() - rest.len())
    } else if rest.is_empty() {
        Ok(s.len())
    } else {
        Err(SrtError::ExpectedNewline {
            position: position + s.len() - line_ending.len(),
        })
    }
}

/// Where a subtitle's text is within the input that follows its timestamps.
pub(crate) struct Text {
    pub start: usize,
    pub end: usize,
    /// The end of the blank lines after the text.
    pub next: usize,
}

/// Finds a subtitle's text in `b`, the input that follows a line of timestamps.
///
/// Blank lines end the text only if the end of input follows, or anything that
/// resembles another subtitle. Otherwise they're kept as part of it, except that an
/// empty line before any text is skipped. Another subtitle also ends the text
/// without a blank line before it, but only if its sequence number and timestamps
/// are valid.
///
/// This looks at a whole block at a time. Only lines that start with a digit can
/// show that the text has ended before them, which [`find_previous_end`] checks.
#[inline(always)]
pub(crate) fn find_text<O: Ops>(ops: O, b: &[u8]) -> Text {
    let first = skip_blank_lines(b, 0);
    let skipped_empty = b[..first]
        .split_inclusive(|&b| b == b'\n')
        .any(|line| matches!(line[0], b'\r' | b'\n'));
    let start = if skipped_empty || first == b.len() {
        first
    } else {
        0
    };
    let text = |end: usize, next| Text {
        start,
        end: end.max(start),
        next,
    };

    // always the start of a line
    let mut pos = first;
    while pos < b.len() {
        let mut padded = [b'!'; 64];
        let block = b[pos..].first_chunk().unwrap_or_else(|| {
            padded[..b.len() - pos].copy_from_slice(&b[pos..]);
            &padded
        });
        let Classes { lf, digit } = ops.classify(block);

        if lf == 0 {
            // either a line that's longer than a block, or the last one
            if digit & 1 != 0
                && let Some((end, next)) = find_previous_end(b, pos)
            {
                return text(end, next);
            }
            let Some(len) = b[pos..].iter().position(|&b| b == b'\n') else {
                break;
            };
            pos += len + 1;
            continue;
        }

        // only look at lines that end within this block
        let complete = u64::MAX >> lf.leading_zeros();
        let starts = ((lf << 1) | 1) & complete;
        let mut numbers = starts & digit;
        while numbers != 0 {
            let line = pos + numbers.trailing_zeros() as usize;
            if let Some((end, next)) = find_previous_end(b, line) {
                return text(end, next);
            }
            numbers &= numbers - 1;
        }
        pos += 64 - lf.leading_zeros() as usize;
    }

    // the last line might not have a line ending
    let last = start_of_line(b, b.len());
    let end = if is_blank(&b[last..]) {
        trim_blank_lines(b, last)
    } else {
        trim_cr(b).len()
    };
    text(end, b.len())
}

/// Returns where the text ended and the next subtitle starts, if the line at
/// `line`, which starts with a digit, shows that there is one.
///
/// After a blank line, that's deliberately loose, so that a malformed subtitle is
/// reported as an error instead of being taken for the previous one's text. It's
/// enough if one of the next two lines resembles timestamps, or if the first one is
/// a number and the second one has anything in common with timestamps.
///
/// Without a blank line, it's only another subtitle if [`is_header`] returns true.
#[inline(never)]
fn find_previous_end(b: &[u8], line: usize) -> Option<(usize, usize)> {
    let end_before = |next: usize| Some((trim_blank_lines(b, next), next));
    let previous = start_of_line(b, line.checked_sub(1)?);
    let is_after_blank = is_blank(&b[previous..line - 1]);

    let contents = line_at(b, line);
    if !contains_arrow(contents) {
        let digits = contents.iter().take_while(|b| b.is_ascii_digit()).count();
        let is_number = is_after_blank && is_blank(&contents[digits..]);
        let is_subtitle = is_number
            && b.get(line + contents.len() + 1..).is_some_and(|rest| {
                let next = line_at(rest, 0);
                contains_arrow(next) || starts_with_hours(next)
            });
        return if is_subtitle { end_before(line) } else { None };
    }

    if is_after_blank {
        return end_before(line);
    }
    let is_previous_after_blank = previous
        .checked_sub(1)
        .is_some_and(|end| is_blank(&b[start_of_line(b, end)..end]));
    if is_previous_after_blank || is_header(&b[previous..line - 1], contents) {
        return end_before(previous);
    }
    None
}

/// Returns the line that starts at `pos`, without its LF.
fn line_at(b: &[u8], pos: usize) -> &[u8] {
    let rest = &b[pos..];
    let len = rest.iter().position(|&b| b == b'\n');
    &rest[..len.unwrap_or(rest.len())]
}

fn contains_arrow(line: &[u8]) -> bool {
    line.windows(2).any(|pair| pair == b"->")
}

/// Returns whether `line` starts with digits and a colon, like a timestamp.
fn starts_with_hours(line: &[u8]) -> bool {
    let digits = line.iter().take_while(|b| b.is_ascii_digit()).count();
    digits > 0 && line.get(digits) == Some(&b':')
}

/// Returns whether two lines, without their LFs, are the sequence number and
/// timestamps of a subtitle, so that [`any_subtitle`] accepts them.
pub(crate) fn is_header(number: &[u8], timestamps: &[u8]) -> bool {
    let is_valid = || {
        let (_, len) = parse_seq(number)?;
        let (_, start_len) = parse_valid_time(timestamps)?;
        let rest = timestamps[start_len..].strip_prefix(TIME_SEPARATOR.as_bytes())?;
        let (_, end_len) = parse_valid_time(rest)?;
        Some(is_blank(&number[len..]) && is_blank(&rest[end_len..]))
    };
    is_valid() == Some(true)
}

/// Returns the start of the line that contains `pos`, or ends there.
fn start_of_line(b: &[u8], pos: usize) -> usize {
    b[..pos]
        .iter()
        .rposition(|&b| b == b'\n')
        .map_or(0, |lf| lf + 1)
}

/// Removes every trailing CR, not just the one in a CRLF.
///
/// If text could end with a CR, serializing it would turn that into part of a
/// CRLF.
pub(crate) fn trim_cr(line: &[u8]) -> &[u8] {
    let len = line.iter().rposition(|&b| b != b'\r').map_or(0, |i| i + 1);
    &line[..len]
}

/// Returns whether `line`, without its LF, is empty or contains only whitespace.
pub(crate) fn is_blank(line: &[u8]) -> bool {
    trim_cr(line).iter().all(|b| matches!(b, b' ' | b'\t'))
}

/// Returns the start of the first line that isn't blank, given the start of a
/// line.
pub(crate) fn skip_blank_lines(b: &[u8], mut pos: usize) -> usize {
    loop {
        // only look at the start of the line, since most lines aren't blank
        let mut end = pos;
        while let Some(b' ' | b'\t') = b.get(end) {
            end += 1;
        }
        while let Some(b'\r') = b.get(end) {
            end += 1;
        }
        match b.get(end) {
            Some(b'\n') => pos = end + 1,
            Some(_) => return pos,
            None => return end,
        }
    }
}

/// Returns the end of the last line before `pos` that isn't blank, given the
/// start of a line. That's 0 if all of them are blank.
fn trim_blank_lines(b: &[u8], mut pos: usize) -> usize {
    while pos > 0 {
        let end = trim_cr(&b[..pos - 1]).len();
        let space = b[..end]
            .iter()
            .rev()
            .take_while(|b| matches!(b, b' ' | b'\t'));
        pos = end - space.count();
        if pos > 0 && b[pos - 1] != b'\n' {
            return end;
        }
    }
    0
}
