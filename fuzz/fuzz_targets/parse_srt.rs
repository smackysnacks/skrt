#![no_main]

use libfuzzer_sys::fuzz_target;
use skrt::Srt;

// Anything that parses must survive being serialized and parsed again.
fuzz_target!(|data: &str| {
    if let Ok(srt) = Srt::try_parse(data) {
        let serialized = srt.serialize();
        let reparsed = Srt::try_parse(&serialized).unwrap();
        assert_eq!(srt, reparsed);
        assert_eq!(serialized, reparsed.serialize());
    }
});
