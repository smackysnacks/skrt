//! A library for parsing and manipulating `SubRip` Text (SRT) subtitle files.
//!
//! SRT is a simple, widely-supported subtitle format used by media players,
//! video editors, and streaming platforms. Each subtitle entry consists of:
//! - A sequential index number
//! - A timestamp range (start --> end)
//! - One or more lines of text
//!
//! # Example
//!
//! ```
//! use skrt::{Srt, Timestamp};
//!
//! // Parse an existing SRT file
//! let data = r#"1
//! 00:00:01,000 --> 00:00:04,000
//! Hello, world!
//!
//! 2
//! 00:00:05,000 --> 00:00:08,000
//! This is a subtitle.
//!
//! "#;
//!
//! let srt = Srt::try_parse(data).unwrap();
//! assert_eq!(2, srt.subtitles().len());
//!
//! // Or build one programmatically
//! let mut srt = Srt::new();
//! srt.add_subtitle(
//!     Timestamp::from_millis(1000).unwrap(),
//!     Timestamp::from_millis(4000).unwrap(),
//!     "Hello, world!".into(),
//! );
//!
//! let output = srt.serialize();
//! ```
//!
//! # Format Details
//!
//! This crate handles common SRT variations:
//! - Both LF and CRLF line endings
//! - Optional UTF-8 BOM at the start of the file
//! - Trailing whitespace after timestamps
//! - Extra blank lines around subtitles, and separators containing whitespace
//! - Files that don't end with a blank line
//! - Missing blank lines between subtitles
//! - Text coordinates after timestamps
//!
//! There's no official specification of SRT, but an empty line always ends a
//! subtitle. So anything after one that isn't another subtitle is an error, even
//! though some programs take it for more text.
//!
//! Timestamps follow the format `HH:MM:SS,mmm` where:
//! - `HH` = hours (00-99), optionally with a single digit
//! - `MM` = minutes (00-59)
//! - `SS` = seconds (00-59)
//! - `mmm` = milliseconds (000-999), optionally without leading zeros. So `,5` is
//!   5 milliseconds rather than half a second, like in FFmpeg and VLC. A period
//!   may precede them instead of a comma.
//!
//! [`Coordinates`] may follow on the same line, in the form
//! `X1:100 X2:600 Y1:400 Y2:440`. They're an unofficial extension that most
//! subtitles don't have. All four are required, in this order, with spaces or tabs
//! before each of them.
//!
//! # Untrusted Input
//!
//! Parsing never panics, and takes time and memory proportional to the size of
//! the input. When handling files from untrusted sources, keep in mind that:
//! - There's no limit on the size of the input, and parsing it can take
//!   several times as much memory. Limit the size before reading a file.
//! - Timestamps aren't checked against each other. A subtitle may end before it
//!   starts, so use checked or saturating arithmetic to calculate durations. The
//!   same goes for coordinates.
//! - Text is returned as is, including any HTML tags and control characters.
//!   Escape it before displaying it in a web page or terminal.
//!
//! # Features
//!
//! This crate has no dependencies by default. These features are optional:
//! - `simd`: uses the best SIMD instructions that the CPU supports, through
//!   [`fearless_simd`](https://docs.rs/fearless_simd). This only makes parsing
//!   and serializing faster, and is worthwhile when handling lots of files.

#![warn(rust_2018_idioms)]

mod describe;
mod ops;
mod parse;
mod portable;
mod serialize;
// this combines bytes into larger numbers in a way that assumes their order
#[cfg(all(feature = "simd", target_endian = "little"))]
mod simd;

use std::{
    borrow::Cow,
    cmp::Ordering,
    error::Error,
    fmt::{self, Display},
};

/// Returns the result of an expression from the current function, evaluated with
/// the fastest available [`ops::Ops`].
macro_rules! return_with_ops {
    ($ops:ident => $result:expr) => {
        #[cfg(all(feature = "simd", target_endian = "little"))]
        {
            let level = fearless_simd::Level::new();
            // without any SIMD instructions, the portable operations are faster
            if !level.is_fallback() {
                return fearless_simd::dispatch!(level, level => {
                    let $ops = simd::Simd(level);
                    $result
                });
            }
        }
        let $ops = portable::Portable;
        return $result;
    };
}

/// Error type for SRT parsing and manipulation operations.
///
/// Errors that include a `position` field report the byte offset into the
/// original input string where the error occurred. To show an error to users,
/// [`describe`](SrtError::describe) turns it into a message with the line and the
/// reason.
///
/// More kinds of errors may be added in any version, so a `match` needs a `_` arm.
///
/// # Example
///
/// ```
/// use skrt::{Srt, SrtError};
///
/// let bad_input = "1\n00:XX:00,000 --> 00:00:01,000\nHello\n\n";
/// let err = Srt::try_parse(bad_input).unwrap_err();
///
/// match err {
///     SrtError::InvalidTimestamp { position } => {
///         println!("Bad timestamp at byte {position}");
///     }
///     _ => {}
/// }
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum SrtError {
    /// Input ended unexpectedly.
    ///
    /// Returned when the input ends where more data is expected, such as in the
    /// middle of a timestamp that's valid so far.
    UnexpectedEof,

    /// Invalid or missing sequence number.
    ///
    /// Each subtitle block must begin with a sequence number. They usually count
    /// up from 1, but may be any number that fits into a `usize`. This error is
    /// returned when the sequence number is missing, too large, or contains
    /// non-digit characters.
    InvalidSequenceNumber {
        /// Byte offset where the invalid sequence number was found.
        position: usize,
    },

    /// Timestamp format is invalid.
    ///
    /// Timestamps must follow the format `HH:MM:SS,mmm`, or one of the
    /// [variations](crate#format-details) of it. This error is returned for
    /// malformed timestamps, invalid digit ranges (e.g., minutes > 59), or
    /// incorrect separators.
    InvalidTimestamp {
        /// Byte offset where the invalid timestamp begins.
        position: usize,
    },

    /// Timestamp value exceeds the maximum representable range.
    ///
    /// The SRT format conventionally supports hours from 00-99, giving a
    /// maximum timestamp of `99:59:59,999` (359,999,999 milliseconds).
    TimestampOutOfRange,

    /// Timestamp value is too small or large to be represented as a `i64`.
    TimestampOverflow,

    /// Shift operation would result in a negative timestamp.
    ///
    /// Returned by [`Timestamp::shift_millis`] when the shift amount would
    /// make the timestamp negative.
    NegativeTimestamp,

    /// Coordinates after the timestamps are invalid.
    ///
    /// They're optional, but if there's an `X1:` after the timestamps and a space or
    /// tab, all four [`Coordinates`] must follow. This error is returned if any of
    /// them are missing, out of order, malformed, or don't fit into a `u32`.
    InvalidCoordinates {
        /// Byte offset where the invalid coordinates begin.
        position: usize,
    },

    /// Expected ` --> ` separator between timestamps.
    ///
    /// The start and end timestamps must be separated by exactly ` --> `
    /// (space, dash, dash, greater-than, space).
    ExpectedTimeSeparator {
        /// Byte offset where the separator was expected.
        position: usize,
    },

    /// Expected whitespace or newline character.
    ///
    /// Returned when a newline was expected (e.g., after a timestamp line)
    /// but other characters were found.
    ExpectedNewline {
        /// Byte offset where the newline was expected.
        position: usize,
    },
}

impl SrtError {
    /// Describes what's wrong with `input`, which has to be the string that
    /// parsing failed for.
    ///
    /// The description contains the line and column, the reason, and an excerpt of
    /// the input that points to the error. Columns count characters, not bytes.
    /// Errors that aren't from parsing are described like [`Display`] does.
    ///
    /// This is meant to be read by people, so the wording may change in any
    /// version. Control characters in the excerpt are escaped, which makes it safe
    /// to print to a terminal, but not to include in HTML.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Srt;
    ///
    /// let data = "1\n00:00:01,000 --> 00:75:02,000\nHello\n";
    /// let err = Srt::try_parse(data).unwrap_err();
    ///
    /// assert_eq!("invalid timestamp at byte 19", err.to_string());
    /// assert_eq!(
    ///     "\
    /// line 2, column 21: invalid timestamp: minutes must be below 60
    ///   00:00:01,000 --> 00:75:02,000
    ///                       ^",
    ///     err.describe(data)
    /// );
    /// ```
    #[must_use]
    pub fn describe(&self, input: &str) -> String {
        describe::describe(self, input)
    }

    /// Returns what's wrong, but not where.
    fn message(&self) -> &'static str {
        match self {
            SrtError::UnexpectedEof => "unexpected end of input",
            SrtError::InvalidSequenceNumber { .. } => "invalid sequence number",
            SrtError::InvalidTimestamp { .. } => "invalid timestamp",
            SrtError::TimestampOutOfRange => "timestamp exceeds maximum range (99:59:59,999)",
            SrtError::TimestampOverflow => "timestamp overflows `i64`",
            SrtError::NegativeTimestamp => "operation would result in negative timestamp",
            SrtError::InvalidCoordinates { .. } => "invalid coordinates",
            SrtError::ExpectedTimeSeparator { .. } => "expected ' --> '",
            SrtError::ExpectedNewline { .. } => "expected newline",
        }
    }

    fn position(&self) -> Option<usize> {
        match *self {
            SrtError::InvalidSequenceNumber { position }
            | SrtError::InvalidTimestamp { position }
            | SrtError::InvalidCoordinates { position }
            | SrtError::ExpectedTimeSeparator { position }
            | SrtError::ExpectedNewline { position } => Some(position),
            SrtError::UnexpectedEof
            | SrtError::TimestampOutOfRange
            | SrtError::TimestampOverflow
            | SrtError::NegativeTimestamp => None,
        }
    }
}

impl Display for SrtError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.message())?;
        if let Some(position) = self.position() {
            write!(f, " at byte {position}")?;
        }
        Ok(())
    }
}

impl Error for SrtError {}

/// A convenient Result type alias for SRT operations.
pub type Result<T> = std::result::Result<T, SrtError>;

/// A collection of subtitles representing an SRT file.
///
/// `Srt` is the main type for working with subtitle data. You can either
/// parse an existing SRT string with [`Srt::try_parse`] or build a new
/// subtitle collection with [`Srt::new`] and [`Srt::add_subtitle`].
///
/// # Lifetime
///
/// The `'a` lifetime allows parsed subtitles to borrow text directly from
/// the input string (zero-copy parsing). When building subtitles
/// programmatically with owned `String` data, use `Srt<'static>`.
///
/// # Example
///
/// ```
/// use skrt::{Srt, Timestamp};
///
/// let mut srt = Srt::new();
///
/// srt.add_subtitle(
///     Timestamp::from_millis(0).unwrap(),
///     Timestamp::from_millis(2000).unwrap(),
///     "First subtitle&quot".into(),
/// );
///
/// srt.add_subtitle(
///     Timestamp::from_millis(2500).unwrap(),
///     Timestamp::from_millis(5000).unwrap(),
///     "Second subtitle".into(),
/// );
///
/// println!("{}", srt.serialize());
/// ```
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct Srt<'a> {
    subtitles: Vec<Subtitle<'a>>,
}

/// A single subtitle entry.
///
/// Each subtitle has a sequence number, start and end timestamps, and text content. The text may
/// contain multiple lines and can include basic HTML-like formatting tags (e.g., `<i>`, `<b>`)
/// which are preserved as-is. Some subtitles also have [`Coordinates`].
///
/// Subtitles are typically accessed through [`Srt::subtitles`] or [`Srt::iter`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Subtitle<'a> {
    seq: usize,
    start: Timestamp,
    end: Timestamp,
    coordinates: Option<Coordinates>,
    text: Cow<'a, str>,
}

impl<'a> Subtitle<'a> {
    /// Returns the sequence number of this subtitle.
    ///
    /// Sequence numbers start at 1 and increment for each subtitle, though parsed files may have
    /// gaps or non-sequential numbering.
    #[must_use]
    pub fn seq(&self) -> usize {
        self.seq
    }

    /// Returns the start timestamp of this subtitle.
    #[must_use]
    pub fn start(&self) -> Timestamp {
        self.start
    }

    /// Returns the end timestamp of this subtitle.
    #[must_use]
    pub fn end(&self) -> Timestamp {
        self.end
    }

    /// Returns where the text is displayed, if this subtitle specifies that.
    #[must_use]
    pub fn coordinates(&self) -> Option<Coordinates> {
        self.coordinates
    }

    /// Returns the text content of this subtitle.
    ///
    /// The text may contain newlines for multi-line subtitles and may
    /// include formatting tags like `<i>` or `<b>`.
    #[must_use]
    pub fn text(&self) -> &str {
        &self.text
    }

    /// Sets the sequence number of this subtitle.
    pub fn set_seq(&mut self, seq: usize) {
        self.seq = seq;
    }

    /// Sets the start timestamp.
    pub fn set_start(&mut self, start: Timestamp) {
        self.start = start;
    }

    /// Sets the end timestamp.
    pub fn set_end(&mut self, end: Timestamp) {
        self.end = end;
    }

    /// Sets where the text is displayed, or removes that with `None`.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Srt;
    ///
    /// let data = "1\n00:00:00,000 --> 00:00:01,000 X1:100 X2:600 Y1:400 Y2:440\nHello\n\n";
    /// let mut srt = Srt::try_parse(data).unwrap();
    ///
    /// for sub in srt.iter_mut() {
    ///     sub.set_coordinates(None);
    /// }
    ///
    /// assert_eq!("1\n00:00:00,000 --> 00:00:01,000\nHello\n\n", srt.serialize());
    /// ```
    pub fn set_coordinates(&mut self, coordinates: Option<Coordinates>) {
        self.coordinates = coordinates;
    }

    /// Sets the subtitle text.
    pub fn set_text(&mut self, text: Cow<'a, str>) {
        self.text = text;
    }
}

/// The area of the video that a subtitle's text is displayed in, in pixels.
///
/// This is an unofficial extension of the format, which follows the timestamps on
/// the same line. Many programs ignore it.
///
/// The top left corner of the video is at 0, 0. There's no way to tell which
/// resolution the coordinates are for, and they aren't checked against each other,
/// so `x2` may be less than `x1`.
///
/// # Display Format
///
/// When formatted with `Display`, coordinates use the same format as in SRT files,
/// such as `X1:100 X2:600 Y1:400 Y2:440`.
///
/// # Example
///
/// ```
/// use skrt::{Coordinates, Srt};
///
/// let data = "1\n00:00:00,000 --> 00:00:01,000 X1:100 X2:600 Y1:400 Y2:440\nHello\n\n";
/// let srt = Srt::try_parse(data).unwrap();
///
/// let coordinates = srt.subtitles()[0].coordinates().unwrap();
/// assert_eq!(Coordinates { x1: 100, x2: 600, y1: 400, y2: 440 }, coordinates);
/// assert_eq!("X1:100 X2:600 Y1:400 Y2:440", coordinates.to_string());
/// ```
#[derive(Debug, Default, PartialEq, Eq, Clone, Copy, Hash)]
pub struct Coordinates {
    /// The left edge.
    pub x1: u32,
    /// The right edge.
    pub x2: u32,
    /// The top edge.
    pub y1: u32,
    /// The bottom edge.
    pub y2: u32,
}

impl Display for Coordinates {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Coordinates { x1, x2, y1, y2 } = self;
        write!(f, "X1:{x1} X2:{x2} Y1:{y1} Y2:{y2}")
    }
}

/// A timestamp representing a point in time within media.
///
/// Timestamps have millisecond precision and support a range from
/// `00:00:00,000` to `99:59:59,999`.
///
/// # Display Format
///
/// When formatted with `Display`, timestamps use the standard SRT format:
/// `HH:MM:SS,mmm` (e.g., `01:23:45,678`).
///
/// # Example
///
/// ```
/// use skrt::Timestamp;
///
/// let ts = Timestamp::from_millis(5025000).unwrap(); // 1h 23m 45s
/// assert_eq!("01:23:45,000", ts.to_string());
/// assert_eq!(5025000, ts.to_millis());
///
/// // Shift the timestamp forward by 500ms
/// let shifted = ts.shift_millis(500).unwrap();
/// assert_eq!("01:23:45,500", shifted.to_string());
/// ```
#[derive(Debug, Default, PartialEq, Eq, Clone, Copy, Hash)]
pub struct Timestamp {
    hours: u16,
    minutes: u16,
    seconds: u16,
    milliseconds: u16,
}

impl Ord for Timestamp {
    fn cmp(&self, other: &Self) -> Ordering {
        self.to_millis().cmp(&other.to_millis())
    }
}

impl PartialOrd for Timestamp {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Display for Timestamp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // formatting padded numbers with `write!` is several times slower. This
        // deliberately doesn't share code with the serializer, since the tests compare
        // the timestamps that it writes to these
        let digit = |n: u16| b'0' + (n % 10) as u8;
        let ascii = [
            digit(self.hours / 10),
            digit(self.hours),
            b':',
            digit(self.minutes / 10),
            digit(self.minutes),
            b':',
            digit(self.seconds / 10),
            digit(self.seconds),
            b',',
            digit(self.milliseconds / 100),
            digit(self.milliseconds / 10),
            digit(self.milliseconds),
        ];
        f.write_str(std::str::from_utf8(&ascii).map_err(|_| fmt::Error)?)
    }
}

impl Timestamp {
    /// Creates a new timestamp from a total number of milliseconds.
    ///
    /// # Errors
    ///
    /// Returns [`SrtError::TimestampOutOfRange`] if `millis` exceeds
    /// 359,999,999 (equivalent to `99:59:59,999`).
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Timestamp;
    ///
    /// let ts = Timestamp::from_millis(3661001).unwrap();
    /// assert_eq!("01:01:01,001", ts.to_string());
    /// ```
    pub fn from_millis(millis: u64) -> Result<Self> {
        let hours = u16::try_from(millis / 3_600_000)
            .ok()
            .filter(|&hours| hours <= 99)
            .ok_or(SrtError::TimestampOutOfRange)?;

        Ok(Timestamp {
            hours,
            minutes: (millis / 60_000 % 60) as u16,
            seconds: (millis / 1_000 % 60) as u16,
            milliseconds: (millis % 1_000) as u16,
        })
    }

    /// Converts this timestamp to a total number of milliseconds.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Timestamp;
    ///
    /// let ts = Timestamp::from_millis(12345).unwrap();
    /// assert_eq!(12345, ts.to_millis());
    /// ```
    #[must_use]
    pub fn to_millis(&self) -> u64 {
        u64::from(self.hours) * 3_600_000
            + u64::from(self.minutes) * 60_000
            + u64::from(self.seconds) * 1_000
            + u64::from(self.milliseconds)
    }

    /// Returns a new timestamp shifted by the given number of milliseconds.
    ///
    /// Positive values shift the timestamp forward (later in time), and
    /// negative values shift it backward (earlier in time).
    ///
    /// # Errors
    ///
    /// - Returns [`SrtError::NegativeTimestamp`] if the shift would result
    ///   in a negative timestamp.
    /// - Returns [`SrtError::TimestampOutOfRange`] if the shift would exceed
    ///   the maximum timestamp value.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Timestamp;
    ///
    /// let ts = Timestamp::from_millis(5000).unwrap();
    ///
    /// // Shift forward
    /// let later = ts.shift_millis(1000).unwrap();
    /// assert_eq!(6000, later.to_millis());
    ///
    /// // Shift backward
    /// let earlier = ts.shift_millis(-2000).unwrap();
    /// assert_eq!(3000, earlier.to_millis());
    /// ```
    pub fn shift_millis(&self, millis: i64) -> Result<Timestamp> {
        let current = i64::try_from(self.to_millis()).map_err(|_| SrtError::TimestampOverflow)?;
        let shifted = current
            .checked_add(millis)
            .ok_or(SrtError::TimestampOverflow)?;
        let shifted = u64::try_from(shifted).map_err(|_| SrtError::NegativeTimestamp)?;

        Timestamp::from_millis(shifted)
    }
}

impl<'a> Srt<'a> {
    /// Constructs an empty `Srt` with no subtitles.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Srt;
    ///
    /// let srt = Srt::new();
    /// assert!(srt.subtitles().is_empty());
    /// ```
    #[must_use]
    pub fn new() -> Srt<'a> {
        Srt {
            subtitles: Vec::new(),
        }
    }

    /// Returns a slice of all subtitles.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Srt;
    ///
    /// let data = "1\n00:00:00,000 --> 00:00:01,000\nHello\n\n";
    /// let srt = Srt::try_parse(data).unwrap();
    ///
    /// for sub in srt.subtitles() {
    ///     println!("{}: {}", sub.start(), sub.text());
    /// }
    /// ```
    #[must_use]
    pub fn subtitles(&self) -> &[Subtitle<'a>] {
        &self.subtitles
    }

    /// Returns an iterator over the subtitles.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Srt;
    ///
    /// let data = "1\n00:00:00,000 --> 00:00:01,000\nHello\n\n2\n00:00:02,000 --> 00:00:03,000\nWorld\n\n";
    /// let srt = Srt::try_parse(data).unwrap();
    ///
    /// let texts: Vec<_> = srt.iter().map(|s| s.text()).collect();
    /// assert_eq!(vec!["Hello", "World"], texts);
    /// ```
    pub fn iter(&self) -> std::slice::Iter<'_, Subtitle<'a>> {
        self.subtitles.iter()
    }

    /// Returns a mutable iterator over the subtitles.
    ///
    /// This allows in-place modification of subtitles, such as adjusting
    /// timestamps or updating text.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::{Srt, Timestamp};
    ///
    /// let data = "1\n00:00:00,000 --> 00:00:01,000\nHello\n\n";
    /// let mut srt = Srt::try_parse(data).unwrap();
    ///
    /// // Shift all subtitles forward by 5 seconds
    /// for sub in srt.iter_mut() {
    ///     sub.set_start(sub.start().shift_millis(5000).unwrap());
    ///     sub.set_end(sub.end().shift_millis(5000).unwrap());
    /// }
    ///
    /// assert_eq!(5000, srt.subtitles()[0].start().to_millis());
    /// ```
    pub fn iter_mut<'b>(&'b mut self) -> std::slice::IterMut<'b, Subtitle<'a>> {
        self.subtitles.iter_mut()
    }

    /// Adds a new subtitle to the end of the collection.
    ///
    /// The sequence number is automatically assigned based on the current
    /// number of subtitles (i.e., the new subtitle gets the next number
    /// in sequence). It doesn't have any [`Coordinates`].
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::{Srt, Timestamp};
    ///
    /// let mut srt = Srt::new();
    ///
    /// srt.add_subtitle(
    ///     Timestamp::from_millis(0).unwrap(),
    ///     Timestamp::from_millis(1000).unwrap(),
    ///     "First".into(),
    /// );
    ///
    /// srt.add_subtitle(
    ///     Timestamp::from_millis(1000).unwrap(),
    ///     Timestamp::from_millis(2000).unwrap(),
    ///     "Second".into(),
    /// );
    ///
    /// assert_eq!(2, srt.subtitles().len());
    /// ```
    pub fn add_subtitle(&mut self, start: Timestamp, end: Timestamp, text: Cow<'a, str>) {
        let sub = Subtitle {
            seq: self.subtitles.len() + 1,
            start,
            end,
            coordinates: None,
            text,
        };

        self.subtitles.push(sub);
    }

    /// Parses an SRT-formatted string.
    ///
    /// This performs zero-copy parsing where possible. Subtitle text is
    /// borrowed directly from the input string.
    ///
    /// # Supported Variations
    ///
    /// - LF (`\n`) and CRLF (`\r\n`) line endings
    /// - Optional UTF-8 BOM at the start
    /// - Trailing whitespace after timestamp lines
    /// - Extra blank lines before, between, and after subtitles
    /// - Separator lines containing spaces or tabs
    /// - Subtitles without any text
    /// - Missing final blank line
    /// - Timestamps with a single digit for hours, a period instead of a comma,
    ///   or fewer than three digits for milliseconds
    /// - [`Coordinates`] after timestamps, such as `X1:100 X2:600 Y1:400 Y2:440`
    ///
    /// An empty line always ends a subtitle. Anything after it has to be another
    /// subtitle, so that mistakes result in an error instead of being taken for
    /// text.
    ///
    /// Without an empty line between them, another subtitle also ends the previous
    /// one, but only if its sequence number, timestamps and any coordinates are valid.
    /// Otherwise it's taken for text, since there's no way to tell the difference.
    /// Lines that contain only spaces or tabs are a part of the text too, except at
    /// its end. If there are more than 12, that's most likely a mistake, so the 13th
    /// one ends the subtitle like an empty line does.
    ///
    /// # Errors
    ///
    /// Returns an [`SrtError`] if the input is malformed. Its
    /// [`describe`](SrtError::describe) method explains what's wrong and where.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::Srt;
    ///
    /// let data = r#"1
    /// 00:00:01,000 --> 00:00:04,000
    /// Hello!
    ///
    /// "#;
    ///
    /// let srt = Srt::try_parse(data).unwrap();
    /// assert_eq!(1, srt.subtitles().len());
    /// ```
    pub fn try_parse(srt: &str) -> Result<Srt<'_>> {
        return_with_ops!(ops => parse::parse(ops, srt));
    }

    /// Reassigns sequence numbers starting from 1.
    ///
    /// This is useful after modifying the subtitle list (e.g., removing
    /// or reordering entries) to ensure sequence numbers are contiguous.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::{Srt, Timestamp};
    ///
    /// let mut srt = Srt::new();
    /// srt.add_subtitle(
    ///     Timestamp::from_millis(0).unwrap(),
    ///     Timestamp::from_millis(1000).unwrap(),
    ///     "Hello".into(),
    /// );
    ///
    /// // After some modifications...
    /// srt.resequence();
    ///
    /// assert_eq!(1, srt.subtitles()[0].seq());
    /// ```
    pub fn resequence(&mut self) {
        for (i, sub) in self.subtitles.iter_mut().enumerate() {
            sub.seq = i + 1;
        }
    }

    /// Serializes the subtitles to an SRT-formatted string.
    ///
    /// Timestamps are always written in the standard format, and [`Coordinates`] with
    /// a single space before each of them and no leading zeros.
    ///
    /// The output uses LF line endings, except that the ones within a subtitle's
    /// text are usually kept as they are. Each subtitle block is separated by a
    /// blank line. Any blank lines and line endings at the end of a subtitle's text
    /// are removed.
    ///
    /// SRT has no way to represent some text. If a subtitle's text contains an empty
    /// line, or anything else that would end it early, all blank lines are removed
    /// from it, and its line endings are changed to LF. If it contains the sequence
    /// number and timestamps of another subtitle, a space is also added before the
    /// number to keep them from being taken for one.
    ///
    /// # Example
    ///
    /// ```
    /// use skrt::{Srt, Timestamp};
    ///
    /// let mut srt = Srt::new();
    /// srt.add_subtitle(
    ///     Timestamp::from_millis(1000).unwrap(),
    ///     Timestamp::from_millis(2000).unwrap(),
    ///     "Hello, world!".into(),
    /// );
    ///
    /// let output = srt.serialize();
    /// assert!(output.contains("00:00:01,000 --> 00:00:02,000"));
    /// assert!(output.contains("Hello, world!"));
    /// ```
    #[must_use]
    pub fn serialize(&self) -> String {
        return_with_ops!(ops => serialize::serialize(ops, &self.subtitles));
    }
}

/// Consuming iterator implementation for `Srt`.
///
/// This allows using `Srt` directly in a `for` loop, consuming the
/// collection and yielding owned [`Subtitle`] values.
///
/// # Example
///
/// ```
/// use skrt::Srt;
///
/// let data = "1\n00:00:00,000 --> 00:00:01,000\nHello\n\n2\n00:00:02,000 --> 00:00:03,000\nWorld\n\n";
/// let srt = Srt::try_parse(data).unwrap();
///
/// for subtitle in srt {
///     println!("{}: {}", subtitle.seq(), subtitle.text());
/// }
/// ```
impl<'a> IntoIterator for Srt<'a> {
    type Item = Subtitle<'a>;
    type IntoIter = std::vec::IntoIter<Subtitle<'a>>;

    fn into_iter(self) -> Self::IntoIter {
        self.subtitles.into_iter()
    }
}

impl<'a, 'b> IntoIterator for &'b Srt<'a> {
    type Item = &'b Subtitle<'a>;
    type IntoIter = std::slice::Iter<'b, Subtitle<'a>>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl<'a, 'b> IntoIterator for &'b mut Srt<'a> {
    type Item = &'b mut Subtitle<'a>;
    type IntoIter = std::slice::IterMut<'b, Subtitle<'a>>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter_mut()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_empty_input() {
        let srt = Srt::try_parse("").unwrap();
        assert_eq!(srt.subtitles, []);
    }

    #[test]
    fn parse_with_bom() {
        let data = "\u{feff}1\n00:00:00,000 --> 00:00:01,000\nHello\n\n";
        let srt = Srt::try_parse(data).unwrap();
        assert_eq!(1, srt.subtitles.len());
    }

    #[test]
    fn parse_crlf_line_endings() {
        let data = "1\r\n00:00:00,000 --> 00:00:01,000\r\nHello\r\n\r\n";
        let srt = Srt::try_parse(data).unwrap();
        assert_eq!(1, srt.subtitles.len());
        assert_eq!("Hello", srt.subtitles[0].text);
    }

    #[test]
    fn parse_single_subtitle() {
        let data = "1\n00:00:00,000 --> 00:00:01,000\nSingle line\n\n";
        let srt = Srt::try_parse(data).unwrap();
        assert_eq!(1, srt.subtitles.len());
        assert_eq!("Single line", srt.subtitles[0].text);
    }

    #[test]
    fn parse_multiline_text() {
        let data = "1\n00:00:00,000 --> 00:00:01,000\nLine 1\nLine 2\nLine 3\n\n";
        let srt = Srt::try_parse(data).unwrap();
        assert_eq!("Line 1\nLine 2\nLine 3", srt.subtitles[0].text);
    }

    #[test]
    fn parse_trailing_whitespace_after_timestamp() {
        let data = "1\n00:00:00,000 --> 00:00:01,000   \nHello\n\n";
        let srt = Srt::try_parse(data).unwrap();
        assert_eq!(1, srt.subtitles.len());
    }

    #[test]
    fn parse_no_trailing_newline() {
        // File ends without double newline after last subtitle
        let data = "1\n00:00:00,000 --> 00:00:01,000\nHello";
        let srt = Srt::try_parse(data).unwrap();
        assert_eq!(1, srt.subtitles.len());
        assert_eq!("Hello", srt.subtitles[0].text);
    }

    #[test]
    fn parse_error_invalid_sequence_number() {
        let data = "abc\n00:00:00,000 --> 00:00:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        assert!(matches!(err, SrtError::InvalidSequenceNumber { .. }));
    }

    #[test]
    fn parse_error_missing_sequence_number() {
        let data = "\n00:00:00,000 --> 00:00:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        assert_eq!(SrtError::InvalidSequenceNumber { position: 1 }, err);
    }

    #[test]
    fn parse_error_sequence_number_followed_by_other_characters() {
        // in the first one, the `00` of the timestamp isn't a sequence number
        for data in [
            "00:00:00,000 --> 00:00:01,000\nHello\n\n",
            "1abc\n00:00:00,000 --> 00:00:01,000\nHello\n\n",
        ] {
            let err = Srt::try_parse(data).unwrap_err();
            assert_eq!(SrtError::InvalidSequenceNumber { position: 0 }, err);
        }
    }

    #[test]
    fn parse_error_invalid_timestamp_format() {
        for time in [
            ":00:00,000",
            "000:00:00,000",
            "00:0:00,000",
            "00:00:0,000",
            "00:00:00:000",
            "00:00:00,",
            "00:00:00",
            "00:00,000",
            "-0:00:00,000",
        ] {
            let data = format!("1\n{time} --> 00:00:01,000\nHello\n\n");
            assert_eq!(
                Err(SrtError::InvalidTimestamp { position: 2 }),
                Srt::try_parse(&data),
                "{time}"
            );
        }
    }

    #[test]
    fn parse_timestamp_variations() {
        for (time, millis) in [
            ("00:00:01,5", 1_005),
            ("00:00:01,05", 1_005),
            ("00:00:01,50", 1_050),
            ("00:00:01,0", 1_000),
            ("00:00:01.500", 1_500),
            ("0:00:01,500", 1_500),
            ("9:59:59.9", 35_999_009),
            ("99:59:59.999", 359_999_999),
        ] {
            for data in [
                format!("1\n{time} --> 00:00:00,000\nA"),
                format!("1\n00:00:00,000 --> {time}\nA"),
                format!("1\n{time} --> {time}"),
            ] {
                let srt = Srt::try_parse(&data).unwrap();
                let (start, end) = (srt.subtitles[0].start, srt.subtitles[0].end);
                assert_eq!(millis, start.max(end).to_millis(), "{data:?}");
            }
        }
    }

    #[test]
    fn parse_coordinates() {
        let coordinates = |x1, x2, y1, y2| Some(Coordinates { x1, x2, y1, y2 });
        for (after_timestamps, expected) in [
            ("", None),
            (" \t", None),
            (" X1:1 X2:2 Y1:3 Y2:4", coordinates(1, 2, 3, 4)),
            // SubRip itself writes them like this
            (
                "  X1:072 X2:448 Y1:034 Y2:096",
                coordinates(72, 448, 34, 96),
            ),
            ("\tX1:1 \t X2:2\tY1:3  Y2:4 \t", coordinates(1, 2, 3, 4)),
            // they aren't checked against each other
            (" X1:9 X2:0 Y1:8 Y2:0", coordinates(9, 0, 8, 0)),
            (
                " X1:4294967295 X2:0000000000000000000001 Y1:0 Y2:4294967295",
                coordinates(u32::MAX, 1, 0, u32::MAX),
            ),
        ] {
            for eol in ["\n", "\r\n", "\r\r\n"] {
                let header = format!("1{eol}00:00:00,000 --> 00:00:01,000{after_timestamps}");
                let second = format!("2{eol}00:00:02,000 --> 00:00:03,000{eol}B{eol}");
                for (data, text) in [
                    (header.clone(), ""),
                    (format!("{header}{eol}{eol}{second}"), ""),
                    (format!("{header}{eol}A{eol}{eol}{second}"), "A"),
                ] {
                    let srt = Srt::try_parse(&data).unwrap();
                    assert_eq!(expected, srt.subtitles[0].coordinates, "{data:?}");
                    assert_eq!(text, srt.subtitles[0].text, "{data:?}");
                    assert!(srt.iter().skip(1).all(|s| s.coordinates.is_none()));
                    assert_eq!(srt, Srt::try_parse(&srt.serialize()).unwrap());
                }
            }
        }
    }

    #[test]
    fn parse_error_invalid_coordinates() {
        for coordinates in [
            "X1:",
            "X1:1",
            "X1:1 X2:2 Y1:3",
            "X1:1 X2:2 Y1:3 Y2:",
            "X1:1 X2:2 Y1:3 Y2:x",
            "X1:1 X2: Y1:3 Y2:4",
            "X1:1 Y1:3 X2:2 Y2:4",
            "X1:1 x2:2 y1:3 y2:4",
            "X1:1X2:2Y1:3Y2:4",
            "X1:1, X2:2, Y1:3, Y2:4",
            "X1: 1 X2: 2 Y1: 3 Y2: 4",
            "X1:-1 X2:2 Y1:3 Y2:4",
            "X1:+1 X2:2 Y1:3 Y2:4",
            "X1:1 X2:2 Y1:3 Y2:4294967296",
            "X1:1 X2:2\n Y1:3 Y2:4",
            "X1:1\r X2:2 Y1:3 Y2:4",
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000 \t{coordinates}\nA\n\n");
            let expected = Err(SrtError::InvalidCoordinates { position: 33 });
            assert_eq!(expected, Srt::try_parse(&data), "{data:?}");
        }

        // these aren't taken for coordinates, or are followed by something else
        for (after_timestamps, position) in [
            ("X1:1 X2:2 Y1:3 Y2:4", 31),
            (" x1:1 x2:2 y1:3 y2:4", 32),
            (" X", 32),
            (" X1", 32),
            (" X1 1", 32),
            (" X2:2 Y1:3 Y2:4", 32),
            (" X1:1 X2:2 Y1:3 Y2:4.5", 51),
            (" X1:1 X2:2 Y1:3 Y2:4 A", 52),
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000{after_timestamps}\nA\n\n");
            let expected = Err(SrtError::ExpectedNewline { position });
            assert_eq!(expected, Srt::try_parse(&data), "{data:?}");
        }
    }

    #[test]
    fn parse_error_too_many_digits_after_comma() {
        let data = "1\n00:00:00,0000 --> 00:00:01,000\nHello\n\n";
        assert_eq!(
            Err(SrtError::ExpectedTimeSeparator { position: 14 }),
            Srt::try_parse(data)
        );
    }

    #[test]
    fn parse_error_invalid_minutes() {
        let data = "1\n00:60:00,000 --> 00:00:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        assert!(matches!(err, SrtError::InvalidTimestamp { .. }));
    }

    #[test]
    fn parse_error_invalid_seconds() {
        let data = "1\n00:00:60,000 --> 00:00:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        assert!(matches!(err, SrtError::InvalidTimestamp { .. }));
    }

    #[test]
    fn parse_error_missing_separator() {
        let data = "1\n00:00:00,000 -> 00:00:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        assert!(matches!(err, SrtError::ExpectedTimeSeparator { .. }));
    }

    #[test]
    fn parse_error_truncated_input() {
        let data = "1\n00:00:00,000 --> 00:00";
        let err = Srt::try_parse(data).unwrap_err();
        assert!(matches!(err, SrtError::UnexpectedEof));
    }

    #[test]
    fn parse_error_eof_only_if_incomplete() {
        for data in ["1", "\u{feff}\n123", "1 ", "1\r", "1\n"] {
            assert_eq!(Err(SrtError::UnexpectedEof), Srt::try_parse(data));
        }
        let complete = "00:00:00,0";
        for len in 0..complete.len() {
            let data = format!("1\n00:00:00,000 --> {}", &complete[..len]);
            assert_eq!(Err(SrtError::UnexpectedEof), Srt::try_parse(&data));
        }
        for len in 0..5 {
            let data = format!("1\n00:00:00,000{}", &" --> "[..len]);
            assert_eq!(Err(SrtError::UnexpectedEof), Srt::try_parse(&data));
        }

        let complete = " \tX1:12 X2:3  Y1:4 Y2:5";
        for len in 0..complete.len() {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000{}", &complete[..len]);
            if complete[..len].trim().is_empty() {
                assert!(Srt::try_parse(&data).is_ok());
            } else {
                assert_eq!(Err(SrtError::UnexpectedEof), Srt::try_parse(&data));
            }
        }

        // nothing that could follow these would make them valid
        for data in ["99999999999999999999", "1a", "a"] {
            let expected = Err(SrtError::InvalidSequenceNumber { position: 0 });
            assert_eq!(expected, Srt::try_parse(data), "{data:?}");
        }
        for end in ["0:00:60,0\nA", "0:60", "00:00\n", "00:00:00;", "x"] {
            let data = format!("1\n00:00:00,000 --> {end}");
            let expected = Err(SrtError::InvalidTimestamp { position: 19 });
            assert_eq!(expected, Srt::try_parse(&data), "{data:?}");
        }
        for coordinates in [
            "X1:x",
            "X1:1\r",
            "X1:1 Y",
            "X1:1X",
            "X1:4294967296",
            "X1:1 \n",
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000 {coordinates}");
            let expected = Err(SrtError::InvalidCoordinates { position: 32 });
            assert_eq!(expected, Srt::try_parse(&data), "{data:?}");
        }
        for separator in ["\nA", " ->", "-->"] {
            let data = format!("1\n00:00:00,000{separator}");
            let expected = Err(SrtError::ExpectedTimeSeparator { position: 14 });
            assert_eq!(expected, Srt::try_parse(&data), "{data:?}");
        }
    }

    #[test]
    fn parse_sequence_numbers_of_every_length() {
        // how they're parsed depends on how many digits there are, and on whether the
        // subtitle is long enough
        for digits in [
            "12345678901234567890",
            "98765432109876543210",
            "00000000000000000001",
        ] {
            for len in 1..=digits.len() {
                let text = "Hello".repeat(10);
                let data = format!(
                    "{}\n00:00:00,000 --> 00:00:01,000\n{text}\n\n",
                    &digits[..len]
                );
                let seq = digits[..len].parse().ok();
                let parsed = Srt::try_parse(&data).ok().map(|srt| srt.subtitles[0].seq);
                assert_eq!(seq, parsed, "{data:?}");
            }
        }
    }

    #[test]
    fn parse_error_position_is_accurate() {
        let data = "1\n00:00:00,000 --> 00:XX:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        // "1\n00:00:00,000 --> " ; 19 bytes
        assert!(matches!(err, SrtError::InvalidTimestamp { position: 19 }));
    }

    #[test]
    fn srt_new_is_empty() {
        let srt = Srt::new();
        assert_eq!(srt.subtitles, []);
    }

    #[test]
    fn srt_add_subtitle() {
        let mut srt = Srt::new();
        srt.add_subtitle(
            Timestamp::from_millis(0).unwrap(),
            Timestamp::from_millis(1000).unwrap(),
            "Hello".into(),
        );
        srt.add_subtitle(
            Timestamp::from_millis(1000).unwrap(),
            Timestamp::from_millis(2000).unwrap(),
            "World".into(),
        );

        assert_eq!(2, srt.subtitles.len());
        assert_eq!(1, srt.subtitles[0].seq);
        assert_eq!(2, srt.subtitles[1].seq);
    }

    #[test]
    fn srt_serialize_roundtrip() {
        let mut srt = Srt::new();
        srt.add_subtitle(
            Timestamp::from_millis(500).unwrap(),
            Timestamp::from_millis(1500).unwrap(),
            "Test subtitle".into(),
        );

        let serialized = srt.serialize();
        let parsed = Srt::try_parse(&serialized).unwrap();

        assert_eq!(srt, parsed);
    }

    /// Parses `data` and returns each subtitle's sequence number and text,
    /// checking along the way that serializing and reparsing changes nothing.
    fn parse_texts(data: &str) -> Vec<(usize, String)> {
        let srt = Srt::try_parse(data).unwrap();
        let serialized = srt.serialize();
        let reparsed = Srt::try_parse(&serialized).unwrap();
        assert_eq!(srt, reparsed);

        srt.iter().map(|s| (s.seq(), s.text().to_owned())).collect()
    }

    /// Serializes a subtitle containing `text`, followed by another subtitle,
    /// and returns the first one's text after reparsing.
    fn reparse_text(text: &str) -> String {
        let mut srt = Srt::new();
        srt.add_subtitle(Timestamp::default(), Timestamp::default(), text.into());
        srt.add_subtitle(Timestamp::default(), Timestamp::default(), "next".into());

        let texts = parse_texts(&srt.serialize());
        assert_eq!(2, texts.len());
        assert_eq!((2, "next".to_owned()), texts[1]);
        texts[0].1.clone()
    }

    fn owned(subtitles: &[(usize, &str)]) -> Vec<(usize, String)> {
        subtitles
            .iter()
            .map(|&(seq, text)| (seq, text.to_owned()))
            .collect()
    }

    #[test]
    fn parse_single_trailing_newline() {
        for eol in ["\n", "\r\n", "\r\r\n"] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\nHello{eol}");
            assert_eq!(owned(&[(1, "Hello")]), parse_texts(&data), "{eol:?}");
        }
    }

    #[test]
    fn parse_repeated_carriage_returns() {
        let data = "1\n00:00:00,000 --> 00:00:01,000\nA\n\n\
                    2 \n00:00:02,000 --> 00:00:03,000\t\nB\n\
                    3\n00:00:04,000 --> 00:00:05,000\n";
        let expected = owned(&[(1, "A"), (2, "B"), (3, "")]);
        for eol in ["\n", "\r\n", "\r\r\n", "\r\r\r\n"] {
            let data = data.replace('\n', eol);
            assert_eq!(expected, parse_texts(&data), "{data:?}");
            // the last line may end with a CR instead
            assert_eq!(expected, parse_texts(data.trim_end_matches('\n')));
        }

        let data = "1\r\r00:00:00,000 --> 00:00:01,000\nA";
        let expected = Err(SrtError::ExpectedNewline { position: 1 });
        assert_eq!(expected, Srt::try_parse(data));
    }

    #[test]
    fn parse_reserves_reasonable_capacity() {
        // the first few are much shorter than the average
        let mut data = "1\n0:00:00,0 --> 0:00:00,0\n".repeat(5);
        data.push_str("6\n00:00:00,000 --> 00:00:01,000\n");
        data.push_str(&"A".repeat(1_000_000));
        data.push_str("\n\n");
        let srt = Srt::try_parse(&data).unwrap().subtitles;
        assert_eq!(6, srt.len());
        assert!(srt.capacity() <= 100, "{}", srt.capacity());
    }

    #[test]
    fn parse_extra_blank_lines() {
        let a = "1\n00:00:00,000 --> 00:00:01,000\nA";
        let b = "2\n00:00:02,000 --> 00:00:03,000\nB";
        for data in [
            format!("\n{a}\n\n{b}\n\n"),
            format!("\u{feff}\n \n{a}\n\n{b}\n\n"),
            format!("{a}\n\n\n{b}\n\n"),
            format!("{a}\n\n \t\n\n{b}\n\n"),
            format!("{a}\n\n{b}\n\n\n"),
            format!("{a}\n\n{b}\n\n \n "),
        ] {
            let expected = owned(&[(1, "A"), (2, "B")]);
            assert_eq!(expected, parse_texts(&data), "{data:?}");
            let crlf = data.replace('\n', "\r\n");
            assert_eq!(expected, parse_texts(&crlf), "{crlf:?}");
        }
    }

    #[test]
    fn parse_only_blank_lines() {
        for data in ["\n", "\r\n", "\u{feff}\n", " \n\t\r\n "] {
            assert_eq!(owned(&[]), parse_texts(data), "{data:?}");
        }
    }

    #[test]
    fn parse_separator_variations() {
        // whitespace-only lines and mixed line endings
        for separator in [
            "\n \n",
            "\n\t \n",
            "\r\n \r\n",
            "\n \n \n",
            "\n\r\n",
            "\r\n\n",
        ] {
            let data = format!(
                "1\n00:00:00,000 --> 00:00:01,000\nA{separator}2\n00:00:02,000 --> 00:00:03,000\nB"
            );
            let expected = owned(&[(1, "A"), (2, "B")]);
            assert_eq!(expected, parse_texts(&data), "{separator:?}");
        }
    }

    #[test]
    fn parse_empty_text() {
        for blank in ["\n", "\r\n", "\n\n", " \n", "\n\n\n"] {
            let data = format!(
                "1\n00:00:00,000 --> 00:00:01,000\n{blank}2\n00:00:02,000 --> 00:00:03,000\n{blank}"
            );
            let expected = owned(&[(1, ""), (2, "")]);
            assert_eq!(expected, parse_texts(&data), "{blank:?}");
        }

        let data = "1\n00:00:00,000 --> 00:00:01,000";
        assert_eq!(owned(&[(1, "")]), parse_texts(data));
    }

    #[test]
    fn parse_error_text_after_empty_line() {
        // the empty line already ended the subtitle, whatever comes before it
        for previous in ["", " \n", "A\n", "A\r\n", "A\n \n", "A\n42\n"] {
            for blank in ["\n", "\r\n", "\r\r\n", "\n\n", "\n \n"] {
                let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{previous}{blank}");
                let position = data.len();
                for (text, expected) in [
                    ("B", SrtError::InvalidSequenceNumber { position }),
                    ("x -> y", SrtError::InvalidSequenceNumber { position }),
                    ("10:30", SrtError::InvalidSequenceNumber { position }),
                    (
                        "1 -> 2",
                        SrtError::ExpectedNewline {
                            position: position + 2,
                        },
                    ),
                    (
                        "42\nB",
                        SrtError::InvalidTimestamp {
                            position: position + 3,
                        },
                    ),
                ] {
                    for end in ["", "\n", "\n\n2\n00:00:02,000 --> 00:00:03,000\nC\n\n"] {
                        let data = format!("{data}{text}{end}");
                        assert_eq!(Err(expected.clone()), Srt::try_parse(&data), "{data:?}");
                    }
                }
            }
        }
    }

    #[test]
    fn parse_whitespace_only_line_within_text() {
        // some files use these to show an empty line in the middle of a subtitle
        for text in [
            "A\n \nB",
            "A\n \t\n \nB",
            " \nA",
            "A\n \n42\nB",
            "A\n \nx -> y",
            "A\n \n1 -> 2",
            "A\n \n9\n10:30",
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}\n\n");
            assert_eq!(owned(&[(1, text)]), parse_texts(&data));
        }
    }

    #[test]
    fn parse_lots_of_whitespace_only_lines() {
        // the 13th one ends the text, wherever it is
        for text in [
            format!("A{}\nB", "\n ".repeat(12)),
            format!("{}B", " \n".repeat(12)),
            format!("{}B", "A\n\t\n".repeat(12)),
            format!("{}B", "A\r\n \r\n".repeat(12)),
            format!("{}B", " A\n  \n\n".repeat(12).replace("\n\n", "\n")),
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}\n\n");
            assert_eq!(owned(&[(1, &text)]), parse_texts(&data));
        }

        let second = "2\n00:00:02,000 --> 00:00:03,000\nC";
        for text in [
            format!("A\n{}", " \n".repeat(13)),
            format!("A\n{}", " \n".repeat(1_000)),
            " \n".repeat(13),
            "A\n\t\n".repeat(13),
            "A\r\n \r\n".repeat(13),
        ] {
            // it makes no difference if there's nothing else that could be text
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}");
            let expected = (1, text.trim_end().to_owned());
            assert_eq!(vec![expected.clone()], parse_texts(&data));
            assert_eq!(
                vec![expected, (2, "C".to_owned())],
                parse_texts(&format!("{data}{second}"))
            );

            let position = data.len();
            assert_eq!(
                Err(SrtError::InvalidSequenceNumber { position }),
                Srt::try_parse(&format!("{data}B\n\n{second}")),
                "{data:?}"
            );
        }
    }

    #[test]
    fn serialize_lots_of_whitespace_only_lines() {
        let mut srt = Srt::new();
        let time = Timestamp::from_millis(0).unwrap();
        for blank_lines in [12, 13] {
            let text = format!("A{}\nB", "\n ".repeat(blank_lines));
            srt.add_subtitle(time, time, text.into());
        }
        let parsed = parse_texts(&srt.serialize());
        assert_eq!(srt.subtitles[0].text, parsed[0].1);
        // these would end the subtitle early
        assert_eq!("A\nB", parsed[1].1);
    }

    #[test]
    fn parse_preserves_text_whitespace_and_line_endings() {
        for text in ["  A  ", "A\r\nB", "\u{a0}", "A\rB"] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}\n\n");
            assert_eq!(owned(&[(1, text)]), parse_texts(&data));
        }
    }

    #[test]
    fn parse_missing_blank_line_between_subtitles() {
        for eol in ["\n", "\r\n"] {
            let data = "1\n00:00:00,000 --> 00:00:01,000\n\
                        2 \n0:00:02.5 --> 00:00:03,000 \nA\n42\n\
                        3\n00:00:04,000 --> 00:00:05,000  X1:1 X2:2 Y1:3 Y2:4\nB\n\n\
                        4\n00:00:06,000 --> 00:00:07,000\nC\n\n"
                .replace('\n', eol);
            let second = format!("A{eol}42");
            let expected = owned(&[(1, ""), (2, &second), (3, "B"), (4, "C")]);
            assert_eq!(expected, parse_texts(&data), "{data:?}");
        }
    }

    #[test]
    fn parse_text_resembling_a_subtitle() {
        // without an empty line before them, these aren't taken for malformed subtitles
        for text in [
            "A\n2\n00:00:02,000 -> 00:00:03,000",
            "A\n2\n00:00:02,000 --> 00:00:03,000 B",
            "A\n2\n00:00:02,000 --> 00:00:03,000 X1:1",
            "A\n2\n00:00:02,000 --> 00:00:03,000 X1:1 X2:2 Y1:3 Y2:4 B",
            "A\n2nd\n00:00:02,000 --> 00:00:03,000",
            "A\n 2\n00:00:02,000 --> 00:00:03,000",
            "A\n99999999999999999999\n00:00:02,000 --> 00:00:03,000",
            "A\n2\n00:00",
            "A\n \n2\n00:00:2,000 --> 00:00:03,000",
            "00:00:02,000 --> 00:00:03,000",
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}\n\n");
            assert_eq!(owned(&[(1, text)]), parse_texts(&data));
        }
    }

    #[test]
    fn parse_error_malformed_subtitle_after_empty_line() {
        // must be reported rather than taken for the text of subtitle 1
        for previous in ["\n", "\n\n", "\n \n", "A\n\n", "A\n \n\n", "A\n \nB\n\n"] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{previous}");
            let position = data.len();
            for (malformed, expected) in [
                (
                    "00:00:02,000 --> 00:00:03,000\nB",
                    SrtError::InvalidSequenceNumber { position },
                ),
                (
                    "abc\n00:00:02,000 --> 00:00:03,000\nB",
                    SrtError::InvalidSequenceNumber { position },
                ),
                (
                    "2\n00:00:02,000 -> 00:00:03,000\nB",
                    SrtError::ExpectedTimeSeparator {
                        position: position + 14,
                    },
                ),
                (
                    "2\n00:00:02,000 -- 00:00:03,000\nB",
                    SrtError::ExpectedTimeSeparator {
                        position: position + 14,
                    },
                ),
                (
                    "2\n 00:00:02,000 --> 00:00:03,000\nB",
                    SrtError::InvalidTimestamp {
                        position: position + 2,
                    },
                ),
                (
                    "2 \r\n-0:00:02,000 --> 00:00:03,000\nB",
                    SrtError::InvalidTimestamp {
                        position: position + 4,
                    },
                ),
                (
                    "99999999999999999999\n00:00:02,000 --> 00:00:03,000\nB",
                    SrtError::InvalidSequenceNumber { position },
                ),
                (
                    "2\n00:00:02,000 --> 00:00:03,000 X1:1\nB",
                    SrtError::InvalidCoordinates {
                        position: position + 32,
                    },
                ),
                // these are cut off
                ("2\n00:00:02,000 --> 00:", SrtError::UnexpectedEof),
                ("2\n00:00:02,000", SrtError::UnexpectedEof),
                ("2\n00:", SrtError::UnexpectedEof),
                ("2\n", SrtError::UnexpectedEof),
                ("2", SrtError::UnexpectedEof),
            ] {
                let data = format!("{data}{malformed}");
                assert_eq!(Err(expected), Srt::try_parse(&data), "{data:?}");
            }
        }
    }

    #[test]
    fn serialize_removes_blank_lines_from_text() {
        for (text, expected) in [
            ("A\n\nB", "A\nB"),
            ("A\r\n\r\nB", "A\nB"),
            ("A\n \n\n\nB\nC", "A\nB\nC"),
            ("\nA", "A"),
            ("A\n", "A"),
            ("A\r\n", "A"),
            ("A\n\n \n", "A"),
            ("\n", ""),
            (" ", ""),
            ("", ""),
        ] {
            assert_eq!(expected, reparse_text(text), "{text:?}");
        }
    }

    #[test]
    fn serialize_text_resembling_a_subtitle() {
        let header = "2\n00:00:05,000 --> 00:00:06,000";
        for text in [
            format!("{header}\nB"),
            format!("A\n{header}\nB"),
            format!("A\n\n{header}\nB"),
            format!("A\n \n{header}\nB"),
            format!(" \n{header}\nB"),
            " \n2\n\n00:00:05,000 --> 00:00:06,000\nB".to_owned(),
        ] {
            // a space keeps the number from starting another subtitle
            let expected = text.replace('2', " 2");
            let expected: Vec<_> = expected.lines().filter(|l| !l.trim().is_empty()).collect();
            assert_eq!(expected.join("\n"), reparse_text(&text), "{text:?}");
        }

        let text = format!("A\n{header} X1:1 X2:2 Y1:3 Y2:4\nB");
        assert_eq!(text.replacen('2', " 2", 1), reparse_text(&text));

        // line endings at the end of text are removed, so they don't make a difference
        for eol in ["\r", "\r\r\n", "\n"] {
            let text = format!("A\n{header}{eol}");
            assert_eq!(format!("A\n {header}"), reparse_text(&text), "{text:?}");
        }

        // these can't be taken for one, so nothing has to change
        for number in ["2nd", "99999999999999999999"] {
            let text = format!("A\n{number}\n00:00:05,000 --> 00:00:06,000");
            assert_eq!(text, reparse_text(&text));
        }
        let text = "A\n2\n00:00:05,000 -> 00:00:06,000";
        assert_eq!(text, reparse_text(text));
    }

    #[test]
    fn serialize_empty_text() {
        let mut srt = Srt::new();
        srt.add_subtitle(Timestamp::default(), Timestamp::default(), "".into());
        srt.add_subtitle(Timestamp::default(), Timestamp::default(), "A".into());

        // An empty line of text, then the blank line that ends the subtitle.
        // skrt 0.1.1 merges the two subtitles if there's only one blank line.
        assert_eq!(
            "1\n00:00:00,000 --> 00:00:00,000\n\n\n\
             2\n00:00:00,000 --> 00:00:00,000\nA\n\n",
            srt.serialize()
        );
    }

    #[test]
    fn serialize_format() {
        let mut srt = Srt::new();
        srt.add_subtitle(
            Timestamp::from_millis(0).unwrap(),
            Timestamp::from_millis(1000).unwrap(),
            "A\n\nB\n".into(),
        );
        srt.add_subtitle(
            Timestamp::from_millis(2000).unwrap(),
            Timestamp::from_millis(3000).unwrap(),
            "C".into(),
        );

        assert_eq!(
            "1\n00:00:00,000 --> 00:00:01,000\nA\nB\n\n\
             2\n00:00:02,000 --> 00:00:03,000\nC\n\n",
            srt.serialize()
        );
    }

    #[test]
    fn serialize_coordinates() {
        let mut srt = Srt::new();
        for text in ["A", "", "B\n\nC", "D"] {
            srt.add_subtitle(Timestamp::default(), Timestamp::default(), text.into());
        }
        let coordinates = Coordinates {
            x1: 0,
            x2: u32::MAX,
            y1: 34,
            y2: 96,
        };
        for subtitle in srt.iter_mut().take(3) {
            assert_eq!(None, subtitle.coordinates());
            subtitle.set_coordinates(Some(coordinates));
        }

        let serialized = srt.serialize();
        assert_eq!(
            "1\n00:00:00,000 --> 00:00:00,000 X1:0 X2:4294967295 Y1:34 Y2:96\nA\n\n\
             2\n00:00:00,000 --> 00:00:00,000 X1:0 X2:4294967295 Y1:34 Y2:96\n\n\n\
             3\n00:00:00,000 --> 00:00:00,000 X1:0 X2:4294967295 Y1:34 Y2:96\nB\nC\n\n\
             4\n00:00:00,000 --> 00:00:00,000\nD\n\n",
            serialized
        );
        let reparsed = Srt::try_parse(&serialized).unwrap();
        assert_eq!(Some(coordinates), reparsed.subtitles[0].coordinates);
        assert_eq!(None, reparsed.subtitles[3].coordinates);
    }

    #[test]
    fn timestamp_zero() {
        let ts = Timestamp::default();
        assert_eq!(0, ts.to_millis());
        assert_eq!("00:00:00,000", ts.to_string());
    }

    #[test]
    fn timestamp_max_valid() {
        let ts = Timestamp::from_millis(359_999_999).unwrap(); // 99:59:59,999
        assert_eq!(99, ts.hours);
        assert_eq!(59, ts.minutes);
        assert_eq!(59, ts.seconds);
        assert_eq!(999, ts.milliseconds);
        assert_eq!("99:59:59,999", ts.to_string());
    }

    #[test]
    fn timestamp_just_over_max() {
        let result = Timestamp::from_millis(360_000_000); // 100:00:00,000
        assert!(matches!(result, Err(SrtError::TimestampOutOfRange)));
    }

    #[test]
    fn timestamp_one_millisecond() {
        let ts = Timestamp::from_millis(1).unwrap();
        assert_eq!(0, ts.hours);
        assert_eq!(0, ts.minutes);
        assert_eq!(0, ts.seconds);
        assert_eq!(1, ts.milliseconds);
    }

    #[test]
    fn timestamp_one_second() {
        let ts = Timestamp::from_millis(1000).unwrap();
        assert_eq!(1, ts.seconds);
        assert_eq!(0, ts.milliseconds);
    }

    #[test]
    fn timestamp_one_minute() {
        let ts = Timestamp::from_millis(60_000).unwrap();
        assert_eq!(1, ts.minutes);
        assert_eq!(0, ts.seconds);
    }

    #[test]
    fn timestamp_one_hour() {
        let ts = Timestamp::from_millis(3_600_000).unwrap();
        assert_eq!(1, ts.hours);
        assert_eq!(0, ts.minutes);
    }

    #[test]
    fn timestamp_shift_to_zero() {
        let ts = Timestamp::from_millis(1000).unwrap();
        let shifted = ts.shift_millis(-1000).unwrap();
        assert_eq!(0, shifted.to_millis());
    }

    #[test]
    fn timestamp_shift_negative_result() {
        let ts = Timestamp::from_millis(1000).unwrap();
        let err = ts.shift_millis(-1001).unwrap_err();
        assert!(matches!(err, SrtError::NegativeTimestamp));
    }

    #[test]
    fn timestamp_shift_overflow() {
        let ts = Timestamp::from_millis(359_999_999).unwrap();
        let err = ts.shift_millis(1).unwrap_err();
        assert!(matches!(err, SrtError::TimestampOutOfRange));
    }

    #[test]
    fn timestamp_from_millis() {
        let ts = Timestamp::from_millis(177_428_182).unwrap();

        assert_eq!(
            Timestamp {
                hours: 49,
                minutes: 17,
                seconds: 8,
                milliseconds: 182
            },
            ts
        );
    }

    #[test]
    fn timestamp_from_millis_overflow() {
        let ts = Timestamp::from_millis(9_999_999_999_999_999);
        assert!(ts.is_err());
    }

    #[test]
    fn timestamp_to_millis() {
        let ts = Timestamp {
            hours: 49,
            minutes: 17,
            seconds: 8,
            milliseconds: 182,
        };

        assert_eq!(177_428_182, ts.to_millis());
    }

    #[test]
    fn timestamp_shift_millis() {
        let t1 = Timestamp::from_millis(12345).unwrap();

        assert_eq!(12346, t1.shift_millis(1).unwrap().to_millis());
        assert_eq!(12344, t1.shift_millis(-1).unwrap().to_millis());
        assert_eq!(0, t1.shift_millis(-12345).unwrap().to_millis());
        assert!(t1.shift_millis(-12346).is_err());
        assert!(t1.shift_millis(9_999_999_999_999_999).is_err());
        assert!(t1.shift_millis(i64::MAX).is_err());
    }

    #[test]
    fn timestamp_ordering() {
        assert!(Timestamp::from_millis(0).unwrap() < Timestamp::from_millis(1).unwrap());
        assert!(Timestamp::from_millis(1).unwrap() > Timestamp::from_millis(0).unwrap());
        assert_eq!(
            Timestamp::from_millis(1).unwrap(),
            Timestamp::from_millis(1).unwrap()
        );
        assert!(
            Timestamp::from_millis(1_234_567).unwrap() < Timestamp::from_millis(1_234_568).unwrap()
        );
        assert!(
            Timestamp::from_millis(1_234_568).unwrap() > Timestamp::from_millis(1_234_567).unwrap()
        );
        assert_eq!(
            Timestamp::from_millis(1_234_568).unwrap(),
            Timestamp::from_millis(1_234_568).unwrap()
        );
    }

    #[test]
    fn timestamp_display() {
        assert_eq!(
            "00:00:00,000",
            Timestamp::from_millis(0).unwrap().to_string()
        );
        assert_eq!(
            "00:00:00,001",
            Timestamp::from_millis(1).unwrap().to_string()
        );
        assert_eq!(
            "49:17:08,182",
            Timestamp::from_millis(177_428_182).unwrap().to_string()
        );
    }

    #[test]
    fn error_is_error_trait() {
        fn assert_error<E: std::error::Error>() {}
        assert_error::<SrtError>();
    }
}
