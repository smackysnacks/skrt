//! The operations that do most of the work, on many bytes at a time.

use crate::Timestamp;

/// Operations that can make use of SIMD instructions.
///
/// Everything else is shared between the implementations, so these are the only
/// things that may differ between platforms.
pub(crate) trait Ops: Copy {
    /// Returns a bit for each of the first 64 bytes that's an LF and is followed
    /// by a space or control character, or that starts a `->`.
    ///
    /// Only after the former may the next line be blank, and only a line with the
    /// latter may be the timestamps of a subtitle. So only these may end a text.
    fn possible_ends(self, window: &[u8; 65]) -> u64;

    /// Like [`Ops::possible_ends`], for the first 32 bytes.
    fn possible_ends_32(self, window: &[u8; 33]) -> u64;

    /// Like [`Ops::possible_ends`], for the first 16 bytes.
    fn possible_ends_16(self, window: &[u8; 17]) -> u64;

    /// Returns which bytes are of each class.
    fn classify(self, block: &[u8; 64]) -> Classes;

    /// Parses a line of timestamps, without its line ending.
    fn parse_times(self, line: &[u8; 29]) -> Option<(Timestamp, Timestamp)>;

    /// Writes a line of timestamps, without its line ending.
    fn write_times(self, line: &mut [u8; 29], start: Timestamp, end: Timestamp);

    /// Calls `f`, without making it a part of the caller.
    ///
    /// This keeps uncommon code from slowing down a loop around it. `f` must be
    /// `#[inline(always)]` to make use of SIMD instructions.
    fn outlined<R>(self, f: impl FnOnce() -> R) -> R;
}

/// A bit for each byte of a block, for each class.
#[derive(Debug, PartialEq)]
pub(crate) struct Classes {
    pub lf: u64,
    pub digit: u64,
}

/// What's subtracted from both halves of a line of timestamps, which overlap...
pub(crate) const TEMPLATE: [u8; 32] = *b"00:00:00,000 -->--> 00:00:00,000";
/// ...and the highest value that may remain in each position.
pub(crate) const LIMIT: [u8; 32] = [
    9, 9, 0, 5, 9, 0, 5, 9, 0, 9, 9, 9, 0, 0, 0, 0, //
    0, 0, 0, 0, 9, 9, 0, 5, 9, 0, 5, 9, 0, 9, 9, 9,
];
