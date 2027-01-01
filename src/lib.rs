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
//!
//! Timestamps follow the format `HH:MM:SS,mmm` where:
//! - `HH` = hours (00-99)
//! - `MM` = minutes (00-59)
//! - `SS` = seconds (00-59)
//! - `mmm` = milliseconds (000-999)
//!
//! # Untrusted Input
//!
//! Parsing never panics, and takes time and memory proportional to the size of
//! the input. When handling files from untrusted sources, keep in mind that:
//! - There's no limit on the size of the input, and parsing it can temporarily
//!   take several times as much memory. Limit the size before reading a file.
//! - Timestamps aren't checked against each other. A subtitle may end before it
//!   starts, so use checked or saturating arithmetic to calculate durations.
//! - Text is returned as is, including any HTML tags and control characters.
//!   Escape it before displaying it in a web page or terminal.

#![warn(rust_2018_idioms)]

use std::{
    borrow::Cow,
    cmp::Ordering,
    error::Error,
    fmt::{self, Display, Write},
};

/// Error type for SRT parsing and manipulation operations.
///
/// Errors that include a `position` field report the byte offset into the
/// original input string where the error occurred. This is useful for
/// displaying user-friendly error messages with location information.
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
pub enum SrtError {
    /// Input ended unexpectedly.
    ///
    /// Returned when the parser reaches the end of input while expecting
    /// more data, such as a complete timestamp.
    UnexpectedEof,

    /// Invalid or missing sequence number.
    ///
    /// Each subtitle block must begin with a positive integer sequence number.
    /// This error is returned when the sequence number is missing, empty,
    /// or contains non-digit characters.
    InvalidSequenceNumber {
        /// Byte offset where the invalid sequence number was found.
        position: usize,
    },

    /// Timestamp format is invalid.
    ///
    /// Timestamps must follow the format `HH:MM:SS,mmm`. This error is
    /// returned for malformed timestamps, invalid digit ranges (e.g.,
    /// minutes > 59), or incorrect separators.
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

impl Display for SrtError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            SrtError::UnexpectedEof => write!(f, "unexpected end of input"),
            SrtError::InvalidSequenceNumber { position } => {
                write!(f, "invalid sequence number at byte {position}")
            }
            SrtError::InvalidTimestamp { position } => {
                write!(f, "invalid timestamp at byte {position}")
            }
            SrtError::TimestampOutOfRange => {
                write!(f, "timestamp exceeds maximum range (99:59:59,999)")
            }
            SrtError::TimestampOverflow => write!(f, "timestamp overflows `i64`"),
            SrtError::NegativeTimestamp => {
                write!(f, "operation would result in negative timestamp")
            }
            SrtError::ExpectedTimeSeparator { position } => {
                write!(f, "expected ' --> ' at byte {position}")
            }
            SrtError::ExpectedNewline { position } => {
                write!(f, "expected newline at byte {position}")
            }
        }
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
/// which are preserved as-is.
///
/// Subtitles are typically accessed through [`Srt::subtitles`] or [`Srt::iter`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Subtitle<'a> {
    seq: usize,
    start: Timestamp,
    end: Timestamp,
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

    /// Sets the subtitle text.
    pub fn set_text(&mut self, text: Cow<'a, str>) {
        self.text = text;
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
        // formatting padded numbers with `write!` takes up most of the time spent
        // serializing, so write the digits directly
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
    /// in sequence).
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
    ///
    /// An empty line ends a subtitle, except that empty lines between the
    /// timestamps and the text are skipped. A line containing only spaces or
    /// tabs is kept as part of the text, unless it's followed by another
    /// subtitle or the end of the input.
    ///
    /// # Errors
    ///
    /// Returns an [`SrtError`] if the input is malformed. The error includes
    /// position information for debugging.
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
    pub fn try_parse(mut srt: &str) -> Result<Srt<'_>> {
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

            subtitles.push(Subtitle {
                seq,
                start: start_time,
                end: end_time,
                text: text.into(),
            });
        }

        Ok(Srt { subtitles })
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
    /// The output uses LF line endings. Each subtitle block is separated
    /// by a blank line.
    ///
    /// SRT has no way to represent blank lines within a subtitle's text. If any
    /// of them would end the subtitle early, all blank lines are removed from
    /// its text.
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
        let mut s = String::new();

        for subtitle in &self.subtitles {
            let _ = writeln!(&mut s, "{}", subtitle.seq);
            let _ = writeln!(&mut s, "{} --> {}", subtitle.start, subtitle.end);
            push_text(&mut s, &subtitle.text);
            s.push_str("\n\n");
        }

        s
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
        let data = "1\n0:00:00,000 --> 00:00:01,000\nHello\n\n";
        let err = Srt::try_parse(data).unwrap_err();
        assert!(matches!(err, SrtError::InvalidTimestamp { .. }));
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
        assert_eq!(Ok(&srt), Srt::try_parse(&serialized).as_ref());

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
    fn parse_blank_line_before_text() {
        for blank in ["\n", "\r\n", "\n\n", " \n\n"] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{blank}A\n\n");
            assert_eq!(owned(&[(1, "A")]), parse_texts(&data), "{blank:?}");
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
        ] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}\n\n");
            assert_eq!(owned(&[(1, text)]), parse_texts(&data));
        }
    }

    #[test]
    fn parse_preserves_text_whitespace_and_line_endings() {
        for text in ["  A  ", "A\r\nB", "\u{a0}", "A\rB"] {
            let data = format!("1\n00:00:00,000 --> 00:00:01,000\n{text}\n\n");
            assert_eq!(owned(&[(1, text)]), parse_texts(&data));
        }
    }

    #[test]
    fn parse_error_text_after_blank_line() {
        // an empty line always ends the subtitle, so `B` isn't part of its text
        let data = "1\n00:00:00,000 --> 00:00:01,000\nA\n\nB\n\n";
        assert_eq!(
            Err(SrtError::InvalidSequenceNumber { position: 35 }),
            Srt::try_parse(data)
        );
    }

    #[test]
    fn parse_error_bad_timestamp_after_whitespace_only_line() {
        // must be reported rather than swallowed into the text of subtitle 1
        let data = "1\n00:00:00,000 --> 00:00:01,000\nA\n \n2\n00:00:02.000 --> 00:00:03.000\nB";
        assert_eq!(
            Err(SrtError::InvalidTimestamp { position: 38 }),
            Srt::try_parse(data)
        );
    }

    #[test]
    fn parse_error_malformed_subtitle_after_ambiguous_blank_line() {
        // must be reported rather than taken for the text of subtitle 1
        for previous in ["\n", "\n\n", " \n", "A\n \n"] {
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
            let expected: Vec<_> = text.lines().filter(|l| !l.trim().is_empty()).collect();
            assert_eq!(expected.join("\n"), reparse_text(&text), "{text:?}");
        }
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
