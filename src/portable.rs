//! Operations without any explicit SIMD, written so that the compiler is able to
//! make use of the instructions that every CPU of the target platform supports.

use crate::{
    Timestamp,
    ops::{Classes, LIMIT, Ops, TEMPLATE},
};

#[derive(Clone, Copy)]
pub(crate) struct Portable;

impl Ops for Portable {
    #[inline(always)]
    fn possible_ends(self, window: &[u8; 65]) -> u64 {
        bitmask::<64>(|i| is_possible_end(window[i], window[i + 1]))
    }

    #[inline(always)]
    fn possible_ends_32(self, window: &[u8; 33]) -> u64 {
        bitmask::<32>(|i| is_possible_end(window[i], window[i + 1]))
    }

    #[inline(always)]
    fn possible_ends_16(self, window: &[u8; 17]) -> u64 {
        bitmask::<16>(|i| is_possible_end(window[i], window[i + 1]))
    }

    #[inline(always)]
    fn classify(self, block: &[u8; 64]) -> Classes {
        Classes {
            lf: bitmask::<64>(|i| block[i] == b'\n'),
            digit: bitmask::<64>(|i| block[i].wrapping_sub(b'0') <= 9),
        }
    }

    #[inline(always)]
    fn parse_times(self, line: &[u8; 29]) -> Option<(Timestamp, Timestamp)> {
        let mut values = [0; 32];
        values[..16].copy_from_slice(&line[..16]);
        values[16..].copy_from_slice(&line[13..]);
        let mut valid = true;
        for i in 0..32 {
            values[i] = values[i].wrapping_sub(TEMPLATE[i]);
            valid &= values[i] <= LIMIT[i];
        }
        if !valid {
            return None;
        }

        let two_digits = |i: usize| u16::from(values[i]) * 10 + u16::from(values[i + 1]);
        let timestamp = |i: usize| Timestamp {
            hours: two_digits(i),
            minutes: two_digits(i + 3),
            seconds: two_digits(i + 6),
            milliseconds: u16::from(values[i + 9]) * 100 + two_digits(i + 10),
        };
        Some((timestamp(0), timestamp(20)))
    }

    #[inline(always)]
    fn write_times(self, line: &mut [u8; 29], start: Timestamp, end: Timestamp) {
        line[..12].copy_from_slice(&format_time(start));
        line[12..17].copy_from_slice(b" --> ");
        line[17..].copy_from_slice(&format_time(end));
    }

    #[inline(never)]
    fn outlined<R>(self, f: impl FnOnce() -> R) -> R {
        f()
    }
}

/// Returns whether a byte is a possible end, given the one after it.
#[inline(always)]
pub(crate) fn is_possible_end(byte: u8, next: u8) -> bool {
    ((byte == b'\n') & (next <= b' ')) | ((byte == b'-') & (next == b'>'))
}

/// Returns a bit for each index that `f` returns true for.
#[inline(always)]
fn bitmask<const N: usize>(f: impl Fn(usize) -> bool) -> u64 {
    let mut bytes = [0; N];
    for (i, byte) in bytes.iter_mut().enumerate() {
        *byte = u8::from(f(i));
    }

    let mut mask = 0;
    for (i, chunk) in bytes.as_chunks().0.iter().enumerate() {
        // this moves the lowest bit of each byte into the highest byte
        let bits = u64::from_le_bytes(*chunk).wrapping_mul(0x0102_0408_1020_4080) >> 56;
        mask |= bits << (8 * i);
    }
    mask
}

/// The digits of each number below 100.
const TWO_DIGITS: [[u8; 2]; 100] = {
    let mut digits = [[0; 2]; 100];
    let mut i = 0;
    while i < 100 {
        digits[i] = [b'0' + i as u8 / 10, b'0' + i as u8 % 10];
        i += 1;
    }
    digits
};

#[inline(always)]
fn format_time(t: Timestamp) -> [u8; 12] {
    let two_digits = |n: u16| TWO_DIGITS[usize::from(n % 100)];
    let [h1, h2] = two_digits(t.hours);
    let [m1, m2] = two_digits(t.minutes);
    let [s1, s2] = two_digits(t.seconds);
    let ms1 = b'0' + (t.milliseconds / 100) as u8;
    let [ms2, ms3] = two_digits(t.milliseconds);
    [h1, h2, b':', m1, m2, b':', s1, s2, b',', ms1, ms2, ms3]
}
