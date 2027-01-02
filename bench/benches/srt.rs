use std::{fmt::Write, hint::black_box};

use criterion::{Criterion, Throughput, criterion_group, criterion_main};
use skrt::{Coordinates, Srt, Timestamp};

/// Roughly the number of subtitles in a feature-length film.
const FILM: usize = 1500;

const ENGLISH: &str = "<i>The battle for Arrakis\ntook everyone by surprise.</i>";
const JAPANESE: &str = "アラキスの戦いは\n誰もが驚いた";

fn timestamps(i: usize) -> (Timestamp, Timestamp) {
    let start = i as u64 * 4_000;
    (
        Timestamp::from_millis(start).unwrap(),
        Timestamp::from_millis(start + 3_217).unwrap(),
    )
}

/// Returns text with 1 to 3 lines of random words, like actual subtitles.
///
/// Repeating the same text makes branches unrealistically easy to predict.
fn varied_text(seed: usize) -> String {
    #[rustfmt::skip]
    const WORDS: [&str; 16] = [
        "I", "the", "spice", "must", "flow", "desert", "a", "Arrakis,", "never", "you", "of",
        "storm", "surprise!", "fear", "is", "mind-killer.",
    ];
    let mut state = (seed as u64 + 1).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    let mut random = |n: usize| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state >> 24) as usize % n
    };
    let lines = [1, 1, 2, 2, 2, 3][random(6)];
    let mut line = || {
        let words = 2 + random(6);
        let words: Vec<_> = (0..words).map(|_| WORDS[random(16)]).collect();
        words.join(" ")
    };
    (0..lines).map(|_| line()).collect::<Vec<_>>().join("\n")
}

/// Writes out a file by hand, so that the input doesn't depend on `serialize`.
fn file(subtitles: usize, text: &str) -> String {
    file_with(subtitles, |_| text.trim_end().to_owned())
}

fn file_with(subtitles: usize, text: impl Fn(usize) -> String) -> String {
    let mut file = String::new();
    for i in 0..subtitles {
        let text = text(i);
        let (start, end) = timestamps(i);
        write!(file, "{}\n{start} --> {end}\n{text}\n\n", i + 1).unwrap();
    }
    file
}

fn parse(c: &mut Criterion) {
    let inputs = [
        ("small", file(3, ENGLISH)),
        ("film", file(FILM, ENGLISH)),
        ("film_varied", file_with(FILM, varied_text)),
        ("film_crlf", file(FILM, ENGLISH).replace('\n', "\r\n")),
        ("film_non_ascii", file(FILM, JAPANESE)),
        (
            "film_coordinates",
            file(FILM, ENGLISH).replace(",217\n", ",217  X1:072 X2:448 Y1:034 Y2:096\n"),
        ),
        ("long_text", file(10, &"All work and no play\n".repeat(500))),
        // whitespace-only lines are a part of the text, which can't have more than 12
        (
            "film_whitespace_line",
            file(FILM, "The battle for Arrakis\n \ntook everyone"),
        ),
        ("film_whitespace_lines", file(FILM, &"A\n \n".repeat(13))),
    ];

    let mut group = c.benchmark_group("parse");
    for (name, input) in &inputs {
        group.throughput(Throughput::Bytes(input.len() as u64));
        group.bench_function(*name, |b| {
            b.iter(|| Srt::try_parse(black_box(input)).unwrap());
        });
    }
    group.finish();
}

fn serialize(c: &mut Criterion) {
    type Text = fn(usize) -> String;
    let coordinates = Coordinates {
        x1: 72,
        x2: 448,
        y1: 34,
        y2: 96,
    };
    let inputs: [(_, Text, _); 4] = [
        ("film", |_| ENGLISH.to_owned(), None),
        ("film_varied", varied_text, None),
        (
            "film_coordinates",
            |_| ENGLISH.to_owned(),
            Some(coordinates),
        ),
        (
            "film_blank_lines",
            |_| "The battle for Arrakis\n\ntook everyone".to_owned(),
            None,
        ),
    ];

    let mut group = c.benchmark_group("serialize");
    for (name, text, coordinates) in inputs {
        let mut srt = Srt::new();
        for i in 0..FILM {
            let (start, end) = timestamps(i);
            srt.add_subtitle(start, end, text(i).into());
        }
        for subtitle in &mut srt {
            subtitle.set_coordinates(coordinates);
        }

        group.throughput(Throughput::Bytes(srt.serialize().len() as u64));
        group.bench_function(name, |b| b.iter(|| black_box(&srt).serialize()));
    }
    group.finish();
}

criterion_group!(benches, parse, serialize);
criterion_main!(benches);
