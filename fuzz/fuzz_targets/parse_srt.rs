#![no_main]

use libfuzzer_sys::fuzz_target;
use skrt::Srt;

// Anything that parses must survive being serialized and parsed again.
fuzz_target!(|data: &str| {
    if let Ok(srt) = Srt::try_parse(data) {
        let serialized = srt.serialize();
        assert_eq!(Ok(&srt), Srt::try_parse(&serialized).as_ref());
    }
});
