# skrt

[![Crates.io](https://img.shields.io/crates/v/skrt.svg)](https://crates.io/crates/skrt)
[![Crates.io Total Downloads](https://img.shields.io/crates/d/skrt)](https://crates.io/crates/skrt)
[![Documentation](https://docs.rs/skrt/badge.svg)](https://docs.rs/skrt)
[![License](https://img.shields.io/crates/l/skrt.svg)](https://github.com/smackysnacks/skrt#license)

A fast, zero-copy parser and serializer for SubRip Text (SRT) subtitle files in Rust.

## Features

- Zero-copy parsing - Subtitle text borrows directly from the input string when possible
- Flexible input handling - Supports LF and CRLF line endings, optional UTF-8 BOM, trailing whitespace, extra blank lines, and missing final newlines
- Shift timestamps forward or backward with millisecond precision
- Create subtitle files programmatically
- Detailed error reporting

## Installation

Add skrt to your Cargo.toml:

```toml
[dependencies]
skrt = "0.1"
```

skrt has no dependencies by default. When handling lots of files, enable the `simd` feature to parse and serialize them even faster.
It uses the best SIMD instructions that the CPU supports, through [fearless_simd](https://crates.io/crates/fearless_simd):

```toml
[dependencies]
skrt = { version = "0.1", features = ["simd"] }
```

## Usage

### Parsing an SRT file

```rust
use skrt::Srt;

let data = r#"1
00:00:01,000 --> 00:00:04,000
Hello, world!

2
00:00:05,000 --> 00:00:08,000
This is a subtitle.

"#;

let srt = Srt::try_parse(data).unwrap();

for subtitle in srt.iter() {
    println!("[{}] {}", subtitle.start(), subtitle.text());
}
```

### Building subtitles programmatically

```rust
use skrt::{Srt, Timestamp};

let mut srt = Srt::new();

srt.add_subtitle(
    Timestamp::from_millis(1000).unwrap(),
    Timestamp::from_millis(4000).unwrap(),
    "First subtitle".into(),
);

srt.add_subtitle(
    Timestamp::from_millis(5000).unwrap(),
    Timestamp::from_millis(8000).unwrap(),
    "Second subtitle".into(),
);

let output = srt.serialize();
println!("{output}");
```

### Shifting timestamps

```rust
use skrt::Srt;

let data = "1\n00:00:01,000 --> 00:00:04,000\nHello\n\n";
let mut srt = Srt::try_parse(data).unwrap();

// Shift all subtitles forward by 5 seconds
for sub in srt.iter_mut() {
    sub.set_start(sub.start().shift_millis(5000).unwrap());
    sub.set_end(sub.end().shift_millis(5000).unwrap());
}

println!("{}", srt.serialize());

```

### Working with timestamps

```rust
use skrt::Timestamp;

let ts = Timestamp::from_millis(5025000).unwrap(); // 1h 23m 45s
assert_eq!("01:23:45,000", ts.to_string());
assert_eq!(5025000, ts.to_millis());

// Timestamps are comparable
let ts2 = Timestamp::from_millis(5025500).unwrap();
assert!(ts < ts2);
```

## Format Details

SRT files consist of subtitle blocks separated by blank lines. Each block contains:

1. A sequence number, usually counting up from 1
1. A timestamp line: HH:MM:SS,mmm --> HH:MM:SS,mmm
1. One or more lines of text

This crate handles common real-world variations:

- Both LF (\n) and CRLF (\r\n) line endings
- Optional UTF-8 BOM at the start of the file
- Trailing whitespace after timestamp lines
- Extra blank lines before, between, and after subtitles
- Separator lines that contain spaces or tabs
- Subtitles without any text
- Files that don't end with a trailing blank line
- Blank lines within a subtitle's text, and missing ones between subtitles
- Timestamps with a single digit for hours, a period instead of a comma, or fewer than three digits for milliseconds. Like in FFmpeg
  and VLC, `00:00:01,5` is 1.005 seconds rather than one and a half.

Blank lines end a subtitle only if another subtitle or the end of the file follows. Otherwise they're kept as part of the text,
except that the ones between the timestamps and the text are skipped if any of them are empty.

After a blank line, anything that resembles another subtitle is taken for one, so that it results in an error if it's malformed.
That's the case if one of the next two lines starts with a digit and contains `->`, or if the next line is a number and the one
after it contains `->` or starts with digits and a colon. Without a blank line before it, another subtitle is only recognized if
its sequence number and timestamps are valid.

Not every program accepts empty lines within a subtitle's text. If there are any, or anything else would end the subtitle early,
`serialize` removes all blank lines from its text. If the text contains the sequence number and timestamps of another subtitle,
`serialize` also adds a space before the number, so that they aren't taken for one. Blank lines at the end of text are always removed.

## Development

### Benchmarks

Run the benchmarks with `just bench`. Results are compared against the previous run. To compare against a specific version instead,
save a baseline there with `just bench --save-baseline before`, then run `just bench --baseline before` on the new version.

To measure the `simd` feature, run `cargo bench --manifest-path bench/Cargo.toml --features simd`. If your Cargo configuration sets `target-cpu=native`, override it with
`RUSTFLAGS="-C target-cpu=x86-64"` to measure what users of the library get by default.

### Sample Files

`tests/samples` contains SRT files that must all parse. The tests pick up any that are added there automatically. Files can be
UTF-8 or UTF-16. Any other encoding works too, but its non-ASCII characters are replaced before parsing.

### Fuzz Testing

Install cargo-fuzz with `cargo +nightly install cargo-fuzz`, then `cd fuzz && cargo +nightly fuzz run -j $(grep -c processor /proc/cpuinfo) parse_srt`.

Add `--features simd` after `run` to test the `simd` feature. The targets are:

- `compare`: checks that parsing and serializing behaves exactly like the much simpler implementation in `tests/reference`
- `parse_srt`: parses arbitrary input, and checks that anything that parses survives being serialized and parsed again
- `serialize_srt`: serializes subtitles with arbitrary text, and checks that the output parses back to the same subtitles
