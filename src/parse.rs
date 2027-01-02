//! Parsing.
//!
//! This first finds the places where a subtitle's text may end, which doesn't
//! depend on where each subtitle starts. That's what allows the CPU to work on
//! several subtitles at once.
//!
//! Subtitles in the most common form are then parsed by [`common_subtitle`]. It
//! leaves anything unusual to [`any_subtitle`].

use crate::{Coordinates, Result, Srt, SrtError, Subtitle, Timestamp, ops::Ops};

#[inline(always)]
pub(crate) fn parse<O: Ops>(ops: O, srt: &str) -> Result<Srt<'_>> {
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
///   be empty.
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
/// those are in the most common form. The text usually ends there too, but doesn't
/// have to.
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
    // this is first because it's what fails if there are coordinates
    let text_start = pos + times_end + line_ending(header, times_end)?;
    let (start_time, end_time) = ops.parse_times(header[times..].first_chunk()?)?;
    if end < text_start {
        return None;
    }
    // if this is the start of a `->` instead of an LF, there's no line ending after it
    let (text_end, next) = if let Some(len) = line_ending(b, end + 1) {
        let mut next = end + 1 + len;
        if b.get(next).is_some_and(|&b| b <= b' ') {
            next = skip_blank_lines(b, next);
        }
        let mut text_end = end;
        while text_end > text_start && b[text_end - 1] == b'\r' {
            text_end -= 1;
        }
        (text_end, next)
    } else {
        let text = ops.outlined(
            #[inline(always)]
            || find_text(ops, &b[text_start..]),
        );
        (text_start + text.end, text_start + text.next)
    };

    let subtitle = Subtitle {
        seq,
        start: start_time,
        end: end_time,
        coordinates: None,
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
    let (seq, len) = parse_number(srt.as_bytes())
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

    // coordinates, which most subtitles don't have
    let (coordinates, len) = parse_coordinates(srt.as_bytes(), pos(srt))?;
    srt = &srt[len..];
    let discard = newline_discard(srt, pos(srt))?;
    srt = &srt[discard..];

    // text, along with the blank lines after it
    let text = find_text(ops, srt.as_bytes());
    let subtitle = Subtitle {
        seq,
        start,
        end,
        coordinates,
        text: srt[..text.end].into(),
    };
    Ok((subtitle, pos(srt) + text.next))
}

const TIME_SEPARATOR: &str = " --> ";

/// Parses the number that `b` starts with, returning it and its length.
fn parse_number(b: &[u8]) -> Option<(usize, usize)> {
    let len = b.iter().take_while(|b| b.is_ascii_digit()).count();
    let number = b[..len].iter().try_fold(0_usize, |number, b| {
        number.checked_mul(10)?.checked_add(usize::from(b - b'0'))
    })?;
    (len > 0).then_some((number, len))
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

/// Parses the coordinates that `b`, which follows the timestamps, starts with.
/// Returns them and their length, including the whitespace before them.
///
/// They're optional, but `X1:` after whitespace can't be the start of anything else.
fn parse_coordinates(b: &[u8], position: usize) -> Result<(Option<Coordinates>, usize)> {
    let spaces = count_spaces(b);
    if spaces == 0 || b.get(spaces) != Some(&b'X') {
        return Ok((None, 0));
    }
    match parse_valid_coordinates(b) {
        Ok((coordinates, len)) => Ok((Some(coordinates), len)),
        Err(EndsTooEarly(true)) => Err(SrtError::UnexpectedEof),
        Err(_) if b[spaces..].starts_with(b"X1:") => Err(SrtError::InvalidCoordinates {
            position: position + spaces,
        }),
        Err(_) => Ok((None, 0)),
    }
}

/// Whether coordinates are only invalid because the input ends before they do.
struct EndsTooEarly(bool);

/// Like [`parse_coordinates`], if there have to be any.
fn parse_valid_coordinates(b: &[u8]) -> std::result::Result<(Coordinates, usize), EndsTooEarly> {
    let mut rest = b;
    let mut next = |name: &[u8]| {
        let contents = &rest[count_spaces(rest)..];
        let has_space = contents.len() < rest.len();
        let (value, len) = contents
            .strip_prefix(name)
            .filter(|_| has_space)
            .and_then(parse_number)
            .and_then(|(number, len)| Some((u32::try_from(number).ok()?, len)))
            .ok_or_else(|| {
                // this is also the case if only the number is missing
                let is_start = has_space && name.starts_with(contents);
                EndsTooEarly(is_start || contents.is_empty())
            })?;
        rest = &contents[name.len() + len..];
        Ok(value)
    };
    let coordinates = Coordinates {
        x1: next(b"X1:")?,
        x2: next(b"X2:")?,
        y1: next(b"Y1:")?,
        y2: next(b"Y2:")?,
    };
    Ok((coordinates, b.len() - rest.len()))
}

/// Returns how many spaces and tabs `b` starts with.
fn count_spaces(b: &[u8]) -> usize {
    b.iter().take_while(|b| matches!(b, b' ' | b'\t')).count()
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

/// Where a subtitle's text ends within the input that follows its timestamps.
pub(crate) struct Text {
    pub end: usize,
    /// The end of the blank lines after the text.
    pub next: usize,
}

/// The most lines that contain only whitespace in a subtitle's text.
pub(crate) const MAX_WHITESPACE_LINES: usize = 12;

/// Finds a subtitle's text in `b`, the input that follows a line of timestamps.
///
/// It ends at the first empty line, or the end of the input. Another subtitle also
/// ends it, but only if its sequence number and timestamps are valid.
///
/// Lines that contain only whitespace don't end it, since that's how some files show
/// an empty line. They're only removed from the end of the text. But if there are more
/// than [`MAX_WHITESPACE_LINES`], that's most likely a mistake, so they do end it.
#[inline(always)]
pub(crate) fn find_text<O: Ops>(ops: O, b: &[u8]) -> Text {
    if is_empty_line(b, 0) {
        return Text {
            end: 0,
            next: skip_blank_lines(b, 0),
        };
    }

    let mut whitespace_lines = usize::from(is_blank_line(b, 0));
    let mut ends = PossibleTextEnds {
        b,
        searched: 0,
        remaining: 0,
    };
    // the end of the last line that was compared with timestamps
    let mut compared = 0;
    while let Some(found) = ends.next(ops) {
        if b[found] == b'\n' {
            let line = found + 1;
            let is_end = is_empty_line(b, line) || {
                whitespace_lines += usize::from(is_blank_line(b, line));
                whitespace_lines > MAX_WHITESPACE_LINES
            };
            if is_end {
                return Text {
                    end: trim_blank_lines(b, line),
                    next: skip_blank_lines(b, line),
                };
            }
            continue;
        }
        // there may be lots of arrows in a line, but looking at it once is enough
        if found < compared {
            continue;
        }

        // this is an arrow, so this line may be the timestamps of another subtitle
        let line = start_of_line(b, found);
        let contents = line_at(b, line);
        if let Some(previous_end) = line.checked_sub(1) {
            let previous = start_of_line(b, previous_end);
            if is_header(&b[previous..previous_end], contents) {
                return Text {
                    end: trim_blank_lines(b, previous),
                    next: previous,
                };
            }
        }
        compared = line + contents.len();
    }

    // the last line might not have a line ending
    let last = start_of_line(b, b.len());
    let end = if is_blank(&b[last..]) {
        trim_blank_lines(b, last)
    } else {
        trim_cr(b).len()
    };
    Text { end, next: b.len() }
}

/// Finds the same places as [`PossibleEnds`], but only within a single text.
///
/// That's usually short, so this searches less at a time.
struct PossibleTextEnds<'a> {
    b: &'a [u8],
    /// Everything before this was searched.
    searched: usize,
    /// A bit for each of the last 32 bytes that were searched, without the ones that
    /// were already returned.
    remaining: u64,
}

impl PossibleTextEnds<'_> {
    #[inline(always)]
    fn next<O: Ops>(&mut self, ops: O) -> Option<usize> {
        while self.remaining == 0 {
            let rest = &self.b[self.searched.min(self.b.len())..];
            self.remaining = if let Some(window) = rest.first_chunk() {
                ops.possible_ends_32(window)
            } else if rest.is_empty() {
                return None;
            } else {
                // the last byte isn't followed by anything, and can't be a possible end
                let mut window = [b'!'; 33];
                window[..rest.len()].copy_from_slice(rest);
                ops.possible_ends_32(&window)
            };
            self.searched += 32;
        }
        let end = self.searched - 32 + self.remaining.trailing_zeros() as usize;
        self.remaining &= self.remaining - 1;
        Some(end)
    }
}

/// Returns whether the line at `pos` has nothing but a line ending.
fn is_empty_line(b: &[u8], pos: usize) -> bool {
    let crs = b[pos..].iter().take_while(|&&b| b == b'\r').count();
    b.get(pos + crs) == Some(&b'\n')
}

/// Returns whether the line at `pos` has nothing but whitespace and a line ending.
fn is_blank_line(b: &[u8], pos: usize) -> bool {
    is_empty_line(b, pos + count_spaces(&b[pos..]))
}

/// Returns the line that starts at `pos`, without its LF.
fn line_at(b: &[u8], pos: usize) -> &[u8] {
    let rest = &b[pos..];
    let len = rest.iter().position(|&b| b == b'\n');
    &rest[..len.unwrap_or(rest.len())]
}

/// Returns whether two lines, without their LFs, are the sequence number and
/// timestamps of a subtitle, so that [`any_subtitle`] accepts them. The latter may
/// include coordinates.
pub(crate) fn is_header(number: &[u8], timestamps: &[u8]) -> bool {
    let is_valid = || {
        let (_, len) = parse_number(number)?;
        let (_, start_len) = parse_valid_time(timestamps)?;
        let rest = timestamps[start_len..].strip_prefix(TIME_SEPARATOR.as_bytes())?;
        let (_, end_len) = parse_valid_time(rest)?;
        let rest = &rest[end_len..];
        let coordinates_len = parse_valid_coordinates(rest).map_or(0, |(_, len)| len);
        Some(is_blank(&number[len..]) && is_blank(&rest[coordinates_len..]))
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
