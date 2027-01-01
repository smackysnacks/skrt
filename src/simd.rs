//! Operations that use the best SIMD instructions that the CPU supports.

use fearless_simd::{prelude::*, u8x16, u8x32, u16x8, u16x16};

use crate::{
    Timestamp,
    ops::{Classes, LIMIT, Ops, TEMPLATE},
};

/// Uses the instructions that `S` stands for.
#[derive(Clone, Copy)]
pub(crate) struct Simd<S>(pub S);

impl<S: fearless_simd::Simd> Ops for Simd<S> {
    #[inline(always)]
    fn possible_ends(self, window: &[u8; 65]) -> u64 {
        let mut ends = 0;
        for i in (0..64).step_by(S::u8s::LEN) {
            ends |= possible_ends::<S, S::u8s>(self.0, &window[i..]) << i;
        }
        ends
    }

    #[inline(always)]
    fn possible_ends_32(self, window: &[u8; 33]) -> u64 {
        possible_ends::<S, u8x32<S>>(self.0, window)
    }

    #[inline(always)]
    fn possible_ends_16(self, window: &[u8; 17]) -> u64 {
        possible_ends::<S, u8x16<S>>(self.0, window)
    }

    #[inline(always)]
    fn classify(self, block: &[u8; 64]) -> Classes {
        let (mut lf, mut digit) = (0, 0);
        for i in (0..64).step_by(S::u8s::LEN) {
            let bytes = S::u8s::from_slice(self.0, &block[i..i + S::u8s::LEN]);
            lf |= bytes.simd_eq(b'\n').to_bitmask() << i;
            digit |= (bytes - b'0').simd_le(9).to_bitmask() << i;
        }
        Classes { lf, digit }
    }

    #[inline(always)]
    fn parse_times(self, line: &[u8; 29]) -> Option<(Timestamp, Timestamp)> {
        let simd = self.0;
        let halves =
            u8x16::from_slice(simd, &line[..16]).combine(u8x16::from_slice(simd, &line[13..]));
        let values = halves - u8x32::simd_from(simd, TEMPLATE);
        if !values.simd_le(u8x32::simd_from(simd, LIMIT)).all_true() {
            return None;
        }

        // lanes are `tens + 256 * ones`, and this leaves `tens * 10 + ones` in the high byte
        let low: u16x16<S> = place(simd, values, &TWO_DIGITS).bitcast();
        let high: u16x16<S> = place(simd, values, &HUNDREDS).bitcast();
        let t = (((low * 2561) >> 8) + high * 100).to_array();
        let timestamp = |i: usize| Timestamp {
            hours: t[i],
            minutes: t[i + 1],
            seconds: t[i + 2],
            milliseconds: t[i + 3],
        };
        Some((timestamp(0), timestamp(8)))
    }

    #[inline(always)]
    fn write_times(self, line: &mut [u8; 29], start: Timestamp, end: Timestamp) {
        let simd = self.0;
        let t = u16x8::simd_from(
            simd,
            [
                start.hours,
                start.minutes,
                start.seconds,
                start.milliseconds,
                end.hours,
                end.minutes,
                end.seconds,
                end.milliseconds,
            ],
        );
        // multiplying and shifting divides by 100 and 10 exactly for values below 1000 and 100
        let hundreds = (t * 41) >> 12;
        let low = t - hundreds * 100;
        let tens = (low * 103) >> 10;
        // `tens + 256 * ones`, where `ones` is `low - tens * 10`
        let pairs = (low << 8) - tens * 2559;

        let pairs: u8x16<S> = pairs.bitcast();
        let hundreds: u8x16<S> = hundreds.bitcast();
        let halves = place(simd, pairs.combine(pairs), &PLACE_PAIRS)
            + place(simd, hundreds.combine(hundreds), &PLACE_HUNDREDS)
            + u8x32::simd_from(simd, TEMPLATE);
        let (first, second) = halves.split();
        first.store_slice(&mut line[..16]);
        second.store_slice(&mut line[13..]);
    }

    #[cold]
    #[inline(never)]
    fn outlined<R>(self, f: impl FnOnce() -> R) -> R {
        self.0.vectorize(f)
    }
}

#[inline(always)]
fn possible_ends<S, V>(simd: S, window: &[u8]) -> u64
where
    S: fearless_simd::Simd,
    V: SimdInt<S, Element = u8>,
{
    let current = V::from_slice(simd, &window[..V::LEN]);
    let next = V::from_slice(simd, &window[1..=V::LEN]);
    let before_blank = current.simd_eq(b'\n') & next.simd_le(b' ');
    let arrows = current.simd_eq(b'-') & next.simd_eq(b'>');
    (before_blank | arrows).to_bitmask()
}

/// Stands for a place that's left empty.
const X: u8 = 0x80;
/// Moves the last two digits of each number into a 16-bit lane.
const TWO_DIGITS: ([u8; 32], [u8; 32]) = with_mask([
    0, 1, 3, 4, 6, 7, 10, 11, X, X, X, X, X, X, X, X, //
    4, 5, 7, 8, 10, 11, 14, 15, X, X, X, X, X, X, X, X,
]);
/// Moves the first digit of the milliseconds into their 16-bit lane.
const HUNDREDS: ([u8; 32], [u8; 32]) = with_mask([
    X, X, X, X, X, X, 9, X, X, X, X, X, X, X, X, X, //
    X, X, X, X, X, X, 13, X, X, X, X, X, X, X, X, X,
]);

/// Moves pairs of digits into place, in both halves of a timestamp line.
const PLACE_PAIRS: ([u8; 32], [u8; 32]) = with_mask([
    0, 1, X, 2, 3, X, 4, 5, X, X, 6, 7, X, X, X, X, //
    X, X, X, X, 8, 9, X, 10, 11, X, 12, 13, X, X, 14, 15,
]);
/// Moves the first digit of the milliseconds into place.
const PLACE_HUNDREDS: ([u8; 32], [u8; 32]) = with_mask([
    X, X, X, X, X, X, X, X, X, 6, X, X, X, X, X, X, //
    X, X, X, X, X, X, X, X, X, X, X, X, X, 14, X, X,
]);

/// Moves the byte at each index within a half to that place, or zero for `X`.
#[inline(always)]
fn place<S: fearless_simd::Simd>(
    simd: S,
    values: u8x32<S>,
    (indices, used): &([u8; 32], [u8; 32]),
) -> u8x32<S> {
    // what an index that's out of range results in depends on the SIMD level
    values.swizzle_dyn_within_blocks(u8x32::from_slice(simd, indices))
        & u8x32::from_slice(simd, used)
}

/// Adds a mask of the indices that aren't `X`.
const fn with_mask(indices: [u8; 32]) -> ([u8; 32], [u8; 32]) {
    let mut used = [0; 32];
    let mut i = 0;
    while i < 32 {
        if indices[i] != X {
            used[i] = 0xff;
        }
        i += 1;
    }
    (indices, used)
}

#[cfg(test)]
mod tests {
    use fearless_simd::{Level, dispatch};

    use super::*;
    use crate::portable::Portable;

    /// Returns every level that this CPU supports, not just the best one.
    ///
    /// Levels below what's enabled at compile time, such as by `target-cpu=native`,
    /// are never used though, and so aren't tested.
    fn levels() -> Vec<Level> {
        let best = Level::new();
        #[allow(unused_mut)]
        let mut levels = vec![best, Level::baseline()];
        #[cfg(any(target_arch = "x86", target_arch = "x86_64"))]
        {
            levels.extend(best.as_sse2().map(Level::Sse2));
            levels.extend(best.as_sse4_2().map(Level::Sse4_2));
            levels.extend(best.as_avx2().map(Level::Avx2));
        }
        levels
    }

    /// Returns pseudorandom numbers below `n`.
    fn random() -> impl FnMut(usize) -> usize {
        let mut state = 0x2545_f491_4f6c_dd1d_u64;
        move |n| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state >> 20) as usize % n
        }
    }

    #[test]
    fn finds_the_same_bytes_as_portable() {
        let mut random = random();
        for _ in 0..5_000 {
            let window: [u8; 65] = std::array::from_fn(|_| match random(3) {
                0 => random(256) as u8,
                _ => b"\n\n\r \t!/09:\0\x0b\x1f-->>"[random(17)],
            });
            let block = window.first_chunk().unwrap();
            let window_32 = window.first_chunk().unwrap();
            let window_16 = window.first_chunk().unwrap();
            for level in levels() {
                dispatch!(level, simd => {
                    let simd = Simd(simd);
                    assert_eq!(Portable.possible_ends(&window), simd.possible_ends(&window));
                    assert_eq!(Portable.possible_ends_32(window_32), simd.possible_ends_32(window_32));
                    assert_eq!(Portable.possible_ends_16(window_16), simd.possible_ends_16(window_16));
                    assert_eq!(Portable.classify(block), simd.classify(block));
                });
            }
        }
    }

    #[test]
    fn handles_every_timestamp_field() {
        for level in levels() {
            for i in 0..1000 {
                let time = |i: u16| Timestamp {
                    hours: i % 100,
                    minutes: i % 60,
                    seconds: (i + 7) % 60,
                    milliseconds: i,
                };
                let (start, end) = (time(i), time(999 - i));
                dispatch!(level, simd => {
                    let mut line = [0; 29];
                    Simd(simd).write_times(&mut line, start, end);
                    assert_eq!(format!("{start} --> {end}").as_bytes(), line);
                    assert_eq!(Some((start, end)), Simd(simd).parse_times(&line));
                });
            }
        }
    }

    #[test]
    fn rejects_the_same_timestamps_as_portable() {
        let valid = *b"00:00:00,000 --> 99:59:59,999";
        for level in levels() {
            for i in 0..valid.len() {
                for byte in 0..=u8::MAX {
                    let mut line = valid;
                    line[i] = byte;
                    dispatch!(level, simd => {
                        assert_eq!(Portable.parse_times(&line), Simd(simd).parse_times(&line));
                    });
                }
            }
        }
    }
}
