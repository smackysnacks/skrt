#![no_main]

use libfuzzer_sys::fuzz_target;
use skrt::Srt;

// Anything that parses must survive being serialized and parsed again.
fuzz_target!(|data: &str| {
    let parsed = Srt::try_parse(data);
    if let Err(err) = &parsed {
        // the excerpt is limited, so that this can't be used to fill up logs
        assert!(err.describe(data).len() < 3_000);
    }
    if let Ok(srt) = parsed {
        let serialized = srt.serialize();
        let reparsed = Srt::try_parse(&serialized).unwrap();
        assert_eq!(srt, reparsed);
        assert_eq!(serialized, reparsed.serialize());
    }
});
