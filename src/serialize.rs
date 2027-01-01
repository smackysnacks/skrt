//! Serializing.

use crate::{
    Subtitle,
    ops::Ops,
    parse::{find_text, is_blank, is_header, skip_blank_lines, trim_cr},
    portable::is_possible_end,
};

#[inline(always)]
pub(crate) fn serialize<O: Ops>(ops: O, subtitles: &[Subtitle<'_>]) -> String {
    let mut out = with_estimated_capacity(subtitles);
    let mut header = Header::new();

    for subtitle in subtitles {
        header.set_seq(subtitle.seq);
        let times = header.bytes.0[SEQ_END + 1..].first_chunk_mut().unwrap();
        ops.write_times(times, subtitle.start, subtitle.end);
        header.push_to(&mut out);

        if is_common(ops, subtitle.text.as_bytes()) {
            push_common(&mut out, &subtitle.text);
        } else {
            ops.outlined(
                #[inline(always)]
                || push_text(ops, &mut out, &subtitle.text),
            );
        }
    }
    if !subtitles.is_empty() {
        out.push_str("\n\n");
    }

    out
}

/// Returns an empty string that usually has enough room for all subtitles.
///
/// The estimate is far too high if there are lots of blank lines to remove, so it
/// isn't a reason to fail if there's not enough memory for it.
#[inline(never)]
fn with_estimated_capacity(subtitles: &[Subtitle<'_>]) -> String {
    let capacity = subtitles
        .iter()
        .fold(0_usize, |n, s| n.saturating_add(s.text.len() + 40));
    let mut out = String::new();
    let _ = out.try_reserve(capacity);
    out
}

/// Where the sequence number ends in a header. There's room for the line endings
/// before it, and every possible number.
const SEQ_END: usize = 2 + 20;
const HEADER_END: usize = SEQ_END + 1 + 29 + 1;
/// The length of a header with a sequence number of 6 digits.
const COMMON_LEN: usize = 2 + 6 + 1 + 29 + 1;

/// The line endings that end the previous subtitle, followed by the sequence
/// number and timestamps of the next one.
///
/// All of the bytes are always valid UTF-8, since checking a fixed number of
/// aligned bytes is faster than only checking the ones that are used.
struct Header {
    bytes: Aligned,
    /// The start of the sequence number.
    start: usize,
    seq: Option<usize>,
}

#[repr(align(32))]
struct Aligned([u8; 64]);

impl Header {
    fn new() -> Self {
        let mut bytes = [b'0'; 64];
        bytes[SEQ_END] = b'\n';
        bytes[HEADER_END - 1] = b'\n';
        Header {
            bytes: Aligned(bytes),
            start: SEQ_END,
            seq: None,
        }
    }

    #[inline(always)]
    fn set_seq(&mut self, seq: usize) {
        let b = &mut self.bytes.0;
        if seq > 0 && self.seq == Some(seq - 1) {
            // increment the digits that are already there
            let mut i = SEQ_END - 1;
            while b[i] == b'9' {
                b[i] = b'0';
                i -= 1;
            }
            if i >= self.start {
                b[i] += 1;
            } else {
                b[i - 2..=i].copy_from_slice(b"\n\n1");
                self.start = i;
            }
        } else {
            let mut remaining = seq;
            self.start = SEQ_END;
            loop {
                self.start -= 1;
                b[self.start] = b'0' + (remaining % 10) as u8;
                remaining /= 10;
                if remaining == 0 {
                    break;
                }
            }
            b[self.start - 2..self.start].copy_from_slice(b"\n\n");
        }
        self.seq = Some(seq);
    }

    #[inline(always)]
    fn push_to(&self, out: &mut String) {
        // there's nothing to end before the first subtitle
        let start = if out.is_empty() {
            self.start
        } else {
            self.start - 2
        };
        let len = HEADER_END - start;
        let header = std::str::from_utf8(&self.bytes.0).unwrap();
        if len <= COMMON_LEN {
            // copying a constant length is faster, even if some of it has to be removed
            out.push_str(&header[start..start + COMMON_LEN]);
            out.truncate(out.len() - (COMMON_LEN - len));
        } else {
            out.push_str(&header[start..HEADER_END]);
        }
    }
}

/// Appends text, without calling a function for the most common lengths.
#[inline(always)]
fn push_common(out: &mut String, text: &str) {
    if let 32..=64 = text.len()
        && let (Some(first), Some(last)) = (text.get(..32), text.get(text.len() - 32..))
    {
        out.push_str(first);
        // remove what they have in common
        out.truncate(out.len() - (64 - text.len()));
        out.push_str(last);
    } else {
        out.push_str(text);
    }
}

/// Returns whether none of the lines in `text` can be blank, or end the subtitle
/// in any other way.
#[inline(always)]
fn is_common<O: Ops>(ops: O, text: &[u8]) -> bool {
    matches!((text.first(), text.last()), (Some(b'!'..), Some(b' '..)))
        && find_possible_end(ops, text).is_none()
}

/// Finds the first LF that's followed by a space or control character, or `->`.
///
/// Only after the former may the next line be blank.
#[inline(always)]
fn find_possible_end<O: Ops>(ops: O, b: &[u8]) -> Option<usize> {
    let position = |base: usize, ends: u64| {
        (ends != 0).then(
            #[inline(always)]
            || base + ends.trailing_zeros() as usize,
        )
    };

    // the last window overlaps with the previous one, instead of handling the rest separately
    if let (Some(first), Some(last)) = (b.first_chunk(), b.last_chunk::<33>()) {
        let mut found = position(0, ops.possible_ends_32(first));
        let mut i = 32;
        while found.is_none()
            && i + 33 < b.len()
            && let Some(window) = b[i..].first_chunk()
        {
            found = position(i, ops.possible_ends_32(window));
            i += 32;
        }
        return found.or_else(
            #[inline(always)]
            || position(b.len() - 33, ops.possible_ends_32(last)),
        );
    }
    if let (Some(first), Some(last)) = (b.first_chunk(), b.last_chunk::<17>()) {
        return position(0, ops.possible_ends_16(first)).or_else(
            #[inline(always)]
            || position(b.len() - 17, ops.possible_ends_16(last)),
        );
    }
    b.windows(2).position(|w| is_possible_end(w[0], w[1]))
}

/// Appends subtitle text to `out`.
///
/// If it contains any empty lines, or anything that would end the subtitle early,
/// this removes all blank lines, and adds a space before each sequence number that
/// would still start another subtitle.
#[inline(always)]
fn push_text<O: Ops>(ops: O, out: &mut String, text: &str) {
    let b = text.as_bytes();
    if !has_empty_line(ops, b) {
        let found = find_text(ops, b);
        if found.next == text.len() {
            out.push_str(&text[found.start..found.end]);
            return;
        }
    }

    let start = out.len();
    push_without_blank_lines(ops, out, text);
    if text.contains("->") {
        let text = out.split_off(start);
        push_without_headers(out, &text);
    }
}

/// Returns whether any line of `text` is empty, not counting what's after the last
/// LF.
#[inline(always)]
fn has_empty_line<O: Ops>(ops: O, text: &[u8]) -> bool {
    // always the start of a line, or within a line that isn't empty
    let mut pos = 0;
    loop {
        let crs = text[pos..].iter().take_while(|&&b| b == b'\r').count();
        let is_start = pos == 0 || text[pos - 1] == b'\n';
        if is_start && text.get(pos + crs) == Some(&b'\n') {
            return true;
        }
        pos += crs;
        match find_possible_end(ops, &text[pos..]) {
            Some(found) => pos += found + 1,
            None => return false,
        }
    }
}

#[inline(always)]
fn push_without_blank_lines<O: Ops>(ops: O, out: &mut String, text: &str) {
    let b = text.as_bytes();
    let mut separator = "";
    let mut push_lines = |lines: &str| {
        out.push_str(separator);
        out.push_str(lines);
        separator = "\n";
    };

    if b.contains(&b'\r') {
        // every line may end with CRs, which have to be removed
        for line in text.split('\n') {
            if !is_blank(line.as_bytes()) {
                push_lines(&line[..trim_cr(line.as_bytes()).len()]);
            }
        }
        return;
    }

    // append all of the lines between blank ones at once
    let mut start = skip_blank_lines(b, 0);
    let mut searched = start;
    while start < b.len() {
        let Some(found) = find_possible_end(ops, &b[searched..]) else {
            push_lines(text[start..].trim_end_matches('\n'));
            return;
        };
        let end = searched + found;
        searched = end + 1;
        let next = skip_blank_lines(b, end + 1);
        // the next line can only be blank after an LF, not after the start of a `->`
        if b[end] == b'\n' && next > end + 1 {
            push_lines(&text[start..end]);
            (start, searched) = (next, next);
        }
    }
}

/// Appends text without any blank lines, adding a space before each sequence
/// number that would start another subtitle.
///
/// That's the smallest change that prevents it, and there's no way to escape text.
#[cold]
fn push_without_headers(out: &mut String, text: &str) {
    let mut lines = text.split_inclusive('\n').peekable();
    while let Some(line) = lines.next() {
        let without_lf = |line: &str| line.trim_end_matches('\n').len();
        if let Some(next) = lines.peek()
            && is_header(
                &line.as_bytes()[..without_lf(line)],
                &next.as_bytes()[..without_lf(next)],
            )
        {
            out.push(' ');
        }
        out.push_str(line);
    }
}
