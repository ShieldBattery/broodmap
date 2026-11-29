#![no_main]

use std::io::Read;

use broodmap::Mpq;
use libfuzzer_sys::fuzz_target;

const CHK_PATH: &str = "staredit\\scenario.chk";

/// Reads the CHK whole, then streams it through `read_sector`, through `Read`, and while skipping
/// sectors, asserting that all of them agree with the whole read.
fn read_every_way(mpq: &Mpq<'_>, locale: Option<u16>, skip_pattern: u8) {
    let whole = mpq.read_file(CHK_PATH, locale);

    let streamed = mpq.open_file(CHK_PATH, locale).and_then(|mut file| {
        let mut output = Vec::new();
        while file.read_sector(|piece| output.extend_from_slice(piece))? {}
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

    // Skipped sectors aren't decoded, so they can hide errors; only a successful whole read says
    // what every sector produces.
    let Ok(whole) = whole else {
        return;
    };
    let mut file = mpq.open_file(CHK_PATH, locale).unwrap();
    for sector in 0.. {
        let position = file.position();
        let predicted = file.next_sector_len();
        if skip_pattern & (1 << (sector % 8)) != 0
            && let Some(skipped) = file.skip_sector()
        {
            assert_eq!(Some(skipped), predicted);
            assert_eq!(file.position(), position + skipped);
            continue;
        }

        let mut output = Vec::new();
        if !file
            .read_sector(|piece| output.extend_from_slice(piece))
            .unwrap()
        {
            assert_eq!(predicted, None);
            assert_eq!(position, whole.len());
            break;
        }
        if let Some(predicted) = predicted {
            assert_eq!(predicted, output.len());
        }
        assert!(whole[position..position + output.len()] == output);
        assert_eq!(file.position(), position + output.len());
    }
}

fuzz_target!(|data: &[u8]| {
    let Ok(mpq) = Mpq::from_bytes(data) else {
        return;
    };
    let skip_pattern = data.last().copied().unwrap_or(0);

    // Neutral locale, plus a couple of specific locale values to exercise the locale
    // fallback/search logic in `find_hash_table_entry`.
    read_every_way(&mpq, None, skip_pattern);
    read_every_way(&mpq, Some(0x409), skip_pattern);
    read_every_way(&mpq, Some(0x412), skip_pattern);
});
