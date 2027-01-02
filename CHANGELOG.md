# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- An optional `simd` feature, which makes parsing and serializing even faster by
  using the best SIMD instructions that the CPU supports. It's disabled by
  default, so there are still no dependencies unless it's enabled.
- `Srt::try_parse` accepts timestamps with a single digit for hours, a period
  instead of a comma, or fewer than three digits for milliseconds. Like in FFmpeg
  and VLC, `00:00:01,5` is 1.005 seconds rather than one and a half.
- `Srt::try_parse` accepts repeated carriage returns at the end of sequence
  numbers and timestamps, like it already did at the end of text.
- crates.io `categories` and `keywords` in the package metadata.

### Changed

- Raised the minimum supported Rust version (MSRV) from 1.85.1 to 1.89.0.
- Marked the `Subtitle` getters, `Timestamp::to_millis`, `Srt::new`,
  `Srt::subtitles`, and `Srt::serialize` as `#[must_use]`, so discarding their
  results now produces a warning.
- `Srt::try_parse` reports `InvalidSequenceNumber` instead of `ExpectedNewline`
  when a sequence number is directly followed by other characters, such as when
  a subtitle has no sequence number and starts with its timestamps.
- `Srt::try_parse` keeps blank lines as part of a subtitle's text, unless the end
  of the input follows, or anything that resembles another subtitle. Other text
  after an empty line previously failed with `InvalidSequenceNumber`.
- `Srt::try_parse` only reports `UnexpectedEof` if the input ends within something
  that's valid so far. Otherwise it reports what's invalid, and where.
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
  spaces or tabs or has a different line ending than the line before it. If the
  second subtitle is malformed, that's now reported as an error.
- `Srt::try_parse` recognizes a subtitle without a blank line before it, which
  was previously merged into the text of the previous one.
- `Srt::try_parse` skips empty lines between a subtitle's timestamps and its
  text. Previously a single one became part of the text, and more than one
  failed with `InvalidSequenceNumber`.
- `Srt::serialize` removes blank lines from a subtitle's text when any of them
  is empty, or when anything would end the subtitle early, which previously
  produced files that `Srt::try_parse` rejected. It always removes the ones at
  the end.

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
