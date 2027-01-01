use std::{fmt::Write, hint::black_box};

use criterion::{Criterion, Throughput, criterion_group, criterion_main};
use skrt::{Srt, Timestamp};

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

/// Writes out a file by hand, so that the input doesn't depend on `serialize`.
fn file(subtitles: usize, text: &str) -> String {
    let text = text.trim_end();
    let mut file = String::new();
    for i in 0..subtitles {
        let (start, end) = timestamps(i);
        write!(file, "{}\n{start} --> {end}\n{text}\n\n", i + 1).unwrap();
    }
    file
}

fn parse(c: &mut Criterion) {
    let inputs = [
        ("small", file(3, ENGLISH)),
        ("film", file(FILM, ENGLISH)),
        ("film_crlf", file(FILM, ENGLISH).replace('\n', "\r\n")),
        ("film_non_ascii", file(FILM, JAPANESE)),
        ("long_text", file(10, &"All work and no play\n".repeat(500))),
        // each whitespace-only line may or may not end the subtitle
        ("whitespace_lines", file(1, &"A\n \n".repeat(25_000))),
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
    let inputs = [
        ("film", ENGLISH),
        (
            "film_blank_lines",
            "The battle for Arrakis\n\ntook everyone",
        ),
    ];

    let mut group = c.benchmark_group("serialize");
    for (name, text) in inputs {
        let mut srt = Srt::new();
        for i in 0..FILM {
            let (start, end) = timestamps(i);
            srt.add_subtitle(start, end, text.into());
        }

        group.throughput(Throughput::Bytes(srt.serialize().len() as u64));
        group.bench_function(name, |b| b.iter(|| black_box(&srt).serialize()));
    }
    group.finish();
}

criterion_group!(benches, parse, serialize);
criterion_main!(benches);
