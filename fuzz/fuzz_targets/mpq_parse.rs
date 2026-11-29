#![no_main]

use std::io::Read;

use broodmap::Mpq;
use libfuzzer_sys::fuzz_target;

const CHK_PATH: &str = "staredit\\scenario.chk";

/// Reads the CHK whole, then streams it through `read_sector` and through `Read`, asserting that
/// both agree with the whole read.
fn read_every_way(mpq: &Mpq<'_>, locale: Option<u16>) {
    let whole = mpq.read_file(CHK_PATH, locale);

    let streamed = mpq.open_file(CHK_PATH, locale).and_then(|mut file| {
        let mut output = Vec::new();
        while file.read_sector(|piece| output.extend_from_slice(piece))? {
            // Position counts what each sector handed out
            assert_eq!(file.position(), output.len());
        }
        assert_eq!(file.position(), output.len());
        Ok(output)
    });
    match (&whole, &streamed) {
        (Ok(whole), Ok(streamed)) => assert!(whole == streamed, "read_sector output differs"),
        (Err(whole), Err(streamed)) => assert_eq!(format!("{whole:?}"), format!("{streamed:?}")),
        (whole, streamed) => panic!(
            "read_file gave {:?}, read_sector gave {:?}",
            whole.as_ref().map(Vec::len),
            streamed.as_ref().map(Vec::len)
        ),
    }

    let read = mpq.open_file(CHK_PATH, locale).map(|mut file| {
        let mut output = Vec::new();
        file.read_to_end(&mut output).map(|_| output)
    });
    match (&whole, read) {
        (Ok(whole), Ok(Ok(read))) => assert!(*whole == read, "Read output differs"),
        (Err(_), Err(_) | Ok(Err(_))) => {}
        (whole, read) => panic!(
            "read_file gave {:?}, Read gave {:?}",
            whole.as_ref().map(Vec::len),
            read.map(|read| read.map(|read| read.len()))
        ),
    }
}

fuzz_target!(|data: &[u8]| {
    let Ok(mpq) = Mpq::from_bytes(data) else {
        return;
    };

    // Neutral locale, plus a couple of specific locale values to exercise the locale
    // fallback/search logic in `find_hash_table_entry`.
    read_every_way(&mpq, None);
    read_every_way(&mpq, Some(0x409));
    read_every_way(&mpq, Some(0x412));
});
