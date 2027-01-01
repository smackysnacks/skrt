//! Checks that the library behaves like a much simpler implementation does.

mod reference;

use skrt::{Srt, Timestamp};

/// Pieces of input that are interesting next to each other.
#[rustfmt::skip]
const PIECES: &[&str] = &[
    "\n", "\n", "\n\n", "\n\n", "\r\n", "\r\n\r\n", "\r", " ", "\t", " \n", " \n \n \n", " \r\n",
    "1", "2\n", "->", "-->", "12 -> x\n", "A", "é", "\u{a0}", "\u{feff}", "\u{b}", "\0",
    "1\n00:00:00,000 --> 00:00:01,000\n",
    "2\r\n00:00:02,000 --> 00:00:03,000\r\n",
    "\n\n34\n12:34:56,789 --> 98:59:07,601\n",
    "\n\n1234567\n12:34:56,789 --> 98:59:07,601 \t\n",
    "\n \n12345678\n12:34:56,789 --> 98:59:07,601\n",
    "\n\n5\n00:00:00,000 --> 00:00:01,000\nText of a more typical length,\nover two lines.\n\n",
    "\r\n\r\n6\r\n00:00:00,000 --> 00:00:01,000\r\nA line\r\nand another\r\n\r\n",
    "0:00:02.5 --> 00:00:03,25",
    "\n\n7\n 00:00", "\n\n8\n00:", "\r\r\n", "\n99999999999999999999\n",
    "\n3\n00:00:00,000 --> 00:00:01,000\n",
    "\n- a line\n - another line\n",
    "a line that's longer than sixty-four bytes, so that it doesn't fit into a single block\n",
    "                                                                            \n",
    "\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\r\n",
];

/// Returns pseudorandom numbers below `n`.
fn random() -> impl FnMut(usize) -> usize {
    let mut state = 0x9e37_79b9_7f4a_7c15_u64;
    move |n| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state >> 20) as usize % n
    }
}

/// Returns input that's mostly valid, but never quite ordinary.
fn random_input(random: &mut impl FnMut(usize) -> usize) -> String {
    let mut input = String::new();
    if random(8) > 0 {
        input.push_str("1\n00:00:00,000 --> 00:00:01,000\n");
    }
    for _ in 0..random(30) {
        input.push_str(PIECES[random(PIECES.len())]);
    }

    if random(4) == 0 && !input.is_empty() {
        // replace a character
        let (i, old) = input
            .char_indices()
            .nth(random(input.chars().count()))
            .unwrap();
        let new = [" ", "\n", "\r", "0", "9", ":", ",", "-", ">", "x", ""][random(11)];
        input.replace_range(i..i + old.len_utf8(), new);
    }
    input
}

#[test]
fn parses_like_the_reference() {
    let mut random = random();
    let mut valid = 0;
    for _ in 0..30_000 {
        let input = random_input(&mut random);
        let parsed = Srt::try_parse(&input);
        let parsed = parsed.as_ref().map(|srt| {
            let fields = srt.iter().map(|s| (s.seq(), s.start(), s.end(), s.text()));
            fields.collect::<Vec<_>>()
        });
        valid += usize::from(parsed.is_ok());
        assert_eq!(
            reference::parse(&input),
            parsed.map_err(Clone::clone),
            "{input:?}"
        );
    }
    // make sure that this doesn't only compare errors
    assert!(valid > 5_000, "only {valid} inputs were valid");
}

/// Subtitles that are valid, whatever they're next to.
#[rustfmt::skip]
const SUBTITLES: &[&str] = &[
    "1\n00:00:00,000 --> 00:00:01,000\nAn ordinary subtitle\n\n",
    "23\n00:00:00,000 --> 00:00:01,000\nAnother one,\nwhich has two lines\n\n",
    "456\r\n00:00:00,000 --> 00:00:01,000\r\nWith different line endings\r\n\r\n",
    "1\n00:00:00,000 --> 00:00:01,000\nWithout a blank line after it\n",
    "29\n00:00:00,000 --> 00:00:01,000\nNeither has this\n",
    "384\n00:00:00,000 --> 00:00:01,000\nOr this\n",
    "7890\n00:00:00,000 --> 00:00:01,000\n\n",
    "12345\n00:00:00,000 --> 00:00:01,000\nWith a large number\n\n",
    "678901\n00:00:00,000 --> 00:00:01,000\nWith an even larger one\n\n",
    "1\n0:00:00.5 --> 00:00:01,25\nWith unusual timestamps\n\n",
    "1\n00:00:00,000 --> 00:00:01,000\nWith an arrow -> in the text\n\n",
    "1\n00:00:00,000 --> 00:00:01,000\n \n \n \n \n \nWith blank lines\n \n \n \n\n \n",
    "1\n00:00:00,000 --> 00:00:01,000\nWith an empty line\n\nin the text\n\n",
];

/// The library looks for the ends of subtitles in batches, so this needs inputs
/// that are long enough for lots of them. If it misses one, that only makes a
/// difference for subtitles without a blank line after them.
#[test]
fn parses_long_input_like_the_reference() {
    let mut random = random();
    for i in 0..400 {
        // the last one causes everything to be parsed in another way
        let kinds = SUBTITLES.len() - usize::from(i % 10 > 0);
        let mut input = String::new();
        for _ in 0..random(1_000) {
            let kinds = if random(4) > 0 { 6 } else { kinds };
            input.push_str(SUBTITLES[random(kinds)]);
        }
        if i % 10 == 1 {
            input.push_str("\n\n2\n00:00:00,000 -> 00:00:01,000\nA malformed one");
        }

        let parsed = Srt::try_parse(&input);
        let fields = parsed.as_ref().map(|srt| {
            let fields = srt.iter().map(|s| (s.seq(), s.start(), s.end(), s.text()));
            fields.collect::<Vec<_>>()
        });
        assert_eq!(i % 10 == 1, parsed.is_err(), "{input:?}");
        // printing all of it would take very long
        assert!(
            reference::parse(&input) == fields.map_err(Clone::clone),
            "{input:?}"
        );
        if let Ok(srt) = parsed {
            assert_eq!(reference::serialize(&srt), srt.serialize());
        }
    }
}

#[test]
fn serializes_like_the_reference() {
    let mut random = random();
    for _ in 0..10_000 {
        let mut srt = Srt::new();
        for _ in 0..random(4) {
            let mut time = || Timestamp::from_millis(random(360_000_000) as u64).unwrap();
            let (start, end) = (time(), time());
            srt.add_subtitle(start, end, random_input(&mut random).into());
        }
        // numbers that are consecutive, gain a digit, or are as large as possible
        let first = [0, 1, 8, 98, 999_998, 9_999_999, usize::MAX - 1, usize::MAX][random(8)];
        for (i, subtitle) in srt.iter_mut().enumerate() {
            subtitle.set_seq(first.wrapping_add(i));
        }
        assert_eq!(reference::serialize(&srt), srt.serialize(), "{srt:?}");
    }
}
