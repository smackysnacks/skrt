# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `SrtError::describe`, which explains a parse error with its line and column, the
  reason, and an excerpt of the input that points to it.
- An optional `simd` feature, which makes parsing and serializing even faster by
  using the best SIMD instructions that the CPU supports. It's disabled by
  default, so there are still no dependencies unless it's enabled.
- `Srt::try_parse` accepts timestamps with a single digit for hours, a period
  instead of a comma, or fewer than three digits for milliseconds. Like in FFmpeg
  and VLC, `00:00:01,5` is 1.005 seconds rather than one and a half.
- `Srt::try_parse` accepts text coordinates after timestamps, such as
  `X1:100 X2:600 Y1:400 Y2:440`. They're available through `Subtitle::coordinates` and
  `Subtitle::set_coordinates` as the new type `Coordinates`, and `Srt::serialize`
  writes them.
- `SrtError::InvalidCoordinates`, which reports malformed coordinates.
- `Srt::try_parse` accepts repeated carriage returns at the end of sequence
  numbers and timestamps. It also removes them from the end of text, where it
  previously kept the extra ones.
- crates.io `categories` and `keywords` in the package metadata.

### Changed

- Raised the minimum supported Rust version (MSRV) from 1.85.1 to 1.89.0.
- Marked `SrtError` as `#[non_exhaustive]`, so a `match` on it now needs a `_` arm.
  This allows adding errors without another breaking change.
- Marked the `Subtitle` getters, `Timestamp::to_millis`, `Srt::new`,
  `Srt::subtitles`, and `Srt::serialize` as `#[must_use]`, so discarding their
  results now produces a warning.
- `Srt::try_parse` reports `InvalidSequenceNumber` instead of `ExpectedNewline`
  when a sequence number is directly followed by other characters, such as when
  a subtitle has no sequence number and starts with its timestamps.
- An empty line directly after a subtitle's timestamps now ends it, like it does
  anywhere else. Previously `Srt::try_parse` made it a part of the text.
- More than 12 lines that contain only spaces or tabs also end a subtitle, since
  that many are most likely a mistake. Previously there was no limit.
- `Srt::try_parse` removes lines that contain only spaces or tabs from the end of a
  subtitle's text. Previously it kept them.
- `Srt::try_parse` reports `UnexpectedEof` if the input ends within something that's
  valid so far, now including the first sequence number. Otherwise it reports what's
  invalid, and where.
- `Srt::serialize` adds a space before a line of a subtitle's text if it would
  otherwise start another subtitle, now that those don't need a blank line.
- Parsing and serializing typical files takes about a quarter as much time.

### Removed

- `homepage` from the package metadata, which duplicated `repository`.

### Fixed

- `Srt::try_parse` no longer includes the final line ending in the last
  subtitle's text when the file ends with a single newline.
- `Srt::try_parse` accepts extra blank lines before, between, and after
  subtitles, which previously failed with `InvalidSequenceNumber`.
- `Srt::try_parse` no longer merges a subtitle into the text of the previous one
  when the previous one has no text, or when the line separating them contains
  spaces or tabs or has a different line ending than the line before it.
- `Srt::try_parse` recognizes a subtitle without a blank line before it, which
  was previously merged into the text of the previous one.
- `Srt::serialize` removes all blank lines from a subtitle's text and changes its
  line endings to LF if anything in it would end the subtitle early, such as an
  empty line. Previously `Srt::try_parse` rejected the resulting files, or read them
  differently. It always removes blank lines at the end of text.

## [0.1.1] - 2026-01-20

### Added

- `homepage`, `repository`, and `documentation` links in the package metadata.

## [0.1.0] - 2026-01-20

### Added

- `Srt::try_parse` for parsing SRT text without copying subtitle text. Handles
  LF and CRLF line endings, an optional UTF-8 BOM, trailing whitespace after
  timestamps, and files that don't end with a blank line.
- `Srt::serialize` for writing SRT text.
- `Srt::new` and `Srt::add_subtitle` for building subtitles programmatically.
- `Srt::resequence` for renumbering subtitles sequentially.
- `Srt::subtitles`, `Srt::iter`, `Srt::iter_mut`, and `IntoIterator` for
  `Srt`, `&Srt`, and `&mut Srt`.
- `Subtitle` getters and setters for the sequence number, start and end
  timestamps, and text.
- `Timestamp` with `from_millis`, `to_millis`, overflow-checked
  `shift_millis`, `Display`, and ordering.
- `SrtError` error type, reporting the byte offset of parse errors where
  applicable.

[unreleased]: https://github.com/smackysnacks/skrt/compare/v0.1.1...HEAD
[0.1.1]: https://github.com/smackysnacks/skrt/compare/v0.1.0...v0.1.1
[0.1.0]: https://github.com/smackysnacks/skrt/releases/tag/v0.1.0
