//! Parsing.
//!
//! This first finds the places where a subtitle's text may end, which doesn't
//! depend on where each subtitle starts. That's what allows the CPU to work on
//! several subtitles at once.
//!
//! Subtitles in the most common form are then parsed by [`common_subtitle`]. It
//! leaves anything unusual, including all errors, to [`any_subtitle`].

use crate::{
    Result, Srt, SrtError, Subtitle, Timestamp,
    ops::{Classes, Ops},
};

#[inline(always)]
pub(crate) fn parse<O: Ops>(ops: O, srt: &str) -> Result<Srt<'_>> {
    let b = srt.as_bytes();
    let bom = if srt.starts_with('\u{feff}') { 3 } else { 0 };
    let mut subtitles = Vec::new();
    // the start of the next subtitle
    let mut pos = skip_blank_lines(b, bom);

    let mut ends = PossibleEnds::new();
    while let Some(batch) = ends.next_batch(ops, b, pos) {
        let last = batch.last().copied().unwrap_or(0);
        for &lf in batch {
            if lf < pos {
                if last < pos {
                    break;
                }
                continue;
            }

            let subtitle;
            (subtitle, pos) = match common_subtitle(ops, srt, pos, lf) {
                Some(parsed) => parsed,
                None => ops.outlined(
                    #[inline(always)]
                    || any_subtitle(ops, srt, pos),
                )?,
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
        (subtitle, pos) = ops.outlined(
            #[inline(always)]
            || any_subtitle(ops, srt, pos),
        )?;
        subtitles.push(subtitle);
    }

    Ok(Srt { subtitles })
}

/// Makes room for more subtitles, assuming that the remaining ones are about as
/// long as the previous ones.
#[cold]
#[inline(never)]
fn reserve(subtitles: &mut Vec<Subtitle<'_>>, pos: usize, len: usize) {
    let average = pos / (subtitles.len() + 1);
    let remaining = (len - pos) / average + 2;
    // the first one isn't enough to go by
    subtitles.reserve(if subtitles.is_empty() { 4 } else { remaining });
}

/// How many possible ends to find at a time, at least.
const BATCH: usize = 192;

/// Finds the LFs that are followed by a space or control character, which are the
/// only places where a subtitle's text may end.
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
/// This returns `None` unless it's in the most common form, with text that ends
/// at the LF at `lf`.
#[inline(always)]
fn common_subtitle<O: Ops>(
    ops: O,
    srt: &str,
    pos: usize,
    lf: usize,
) -> Option<(Subtitle<'_>, usize)> {
    let b = srt.as_bytes();
    // enough for everything that precedes the text
    let header: &[u8; 48] = b[pos..].first_chunk()?;
    let (seq, digits) = common_seq(header.first_chunk()?)?;
    let times = digits + line_ending(header, digits)?;
    let times_end = times + 29;
    let (start, end) = ops.parse_times(header[times..].first_chunk()?)?;

    let text_start = pos + times_end + line_ending(header, times_end)?;
    if lf < text_start {
        return None;
    }
    let mut next = lf + 1 + line_ending(b, lf + 1)?;
    if b.get(next).is_some_and(|&b| b <= b' ') {
        next = skip_blank_lines(b, next);
    }
    let mut text_end = lf;
    while text_end > text_start && b[text_end - 1] == b'\r' {
        text_end -= 1;
    }

    let subtitle = Subtitle {
        seq,
        start,
        end,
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
    let start = parse_time(srt, pos(srt))?;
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
    let end = parse_time(srt, pos(srt))?;
    srt = &srt[12..];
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
    let digit = |i: usize| u16::from(b[i] - b'0');

    Ok(Timestamp {
        hours: digit(0) * 10 + digit(1),
        minutes: digit(3) * 10 + digit(4),
        seconds: digit(6) * 10 + digit(7),
        milliseconds: digit(9) * 100 + digit(10) * 10 + digit(11),
    })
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

/// Where a subtitle's text is within the input that follows its timestamps.
pub(crate) struct Text {
    pub start: usize,
    pub end: usize,
    /// The end of the blank lines after the text.
    pub next: usize,
}

/// Finds a subtitle's text in `b`, the input that follows a line of timestamps.
///
/// An empty line after some text always ends it. Other blank lines are
/// ambiguous, and end the text only if a subtitle or the end of input follows:
/// - An empty line before any text may be stray, and is skipped.
/// - A line of only whitespace may be a way to display an empty line, and is
///   kept as part of the text.
///
/// This looks at a whole block at a time. Only empty lines, and lines that start
/// with a digit, can end the text or show that it has ended before. For each of
/// the latter, this looks back at whether there are any blank lines before it.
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
        let Classes { lf, cr, digit } = ops.classify(block);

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
            let next = pos + len + 1;
            if b[pos..pos + len].iter().all(|&b| b == b'\r') {
                return text(trim_blank_lines(b, next), skip_blank_lines(b, next));
            }
            pos = next;
            continue;
        }

        // only look at lines that end within this block
        let complete = u64::MAX >> lf.leading_zeros();
        let starts = ((lf << 1) | 1) & complete;
        // adding a bit to the start of a run of CRs carries it to the byte after them
        let empty = ((starts & cr).wrapping_add(cr) | starts) & lf;
        let before_empty = (empty & empty.wrapping_neg()).wrapping_sub(1);

        let mut numbers = starts & digit & before_empty;
        while numbers != 0 {
            let line = pos + numbers.trailing_zeros() as usize;
            if let Some((end, next)) = find_previous_end(b, line) {
                return text(end, next);
            }
            numbers &= numbers - 1;
        }
        if empty != 0 {
            let next = pos + empty.trailing_zeros() as usize + 1;
            return text(trim_blank_lines(b, next), skip_blank_lines(b, next));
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
/// `line` shows that there is one.
///
/// That's if it resembles timestamps, and one of the two lines before it is blank.
/// This is deliberately loose, so that a malformed subtitle is reported as an
/// error instead of being taken for the previous one's text.
#[inline(never)]
fn find_previous_end(b: &[u8], line: usize) -> Option<(usize, usize)> {
    let contents = b[line..].split(|&b| b == b'\n').next()?;
    if !contents.windows(2).any(|pair| pair == b"->") {
        return None;
    }

    let mut next = line;
    for _ in 0..2 {
        let previous = start_of_line(b, next.checked_sub(1)?);
        if is_blank(&b[previous..next - 1]) {
            return Some((trim_blank_lines(b, next), next));
        }
        next = previous;
    }
    None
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
