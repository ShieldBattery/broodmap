#![no_main]

use broodmap::chk::strings::StringId;
use broodmap::{
    CHK_PATH, ResourceLimits, extract_chk_from_map_with, extract_chk_from_map_with_limits,
};
use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    // Locale/encoding are kept fixed (both auto-detecting via `None`) so this target stays a
    // pure function of the input bytes; auto-detection internally exercises all the
    // encoding/locale paths anyway.
    //
    // The CHK cap is lowered to keep the observed copy below small, and files read whole get the
    // same cap so that reading the CHK whole is held to exactly the checks streaming it is.
    let mut limits = ResourceLimits::default();
    limits.max_chk_bytes = 16 << 20;
    limits.max_mpq_file_bytes = limits.max_chk_bytes;
    let extracted = extract_chk_from_map_with_limits(data, None, None, &limits);
    if let Ok((chk, _mpq)) = &extracted {
        exercise_lazy_accessors(chk);
    }

    // An observer changes nothing about extraction (every sector is read either way, as SC:R
    // does), and it gets exactly what reading the file whole does.
    let mut observed = Vec::new();
    let observing = extract_chk_from_map_with(data, None, None, &limits, |piece| {
        observed.extend_from_slice(piece)
    });
    match (&observing, &extracted) {
        (Ok((chk, mpq)), Ok((expected, _))) => {
            assert_eq!(fingerprint(chk), fingerprint(expected));
            assert!(
                mpq.read_file(CHK_PATH, None)
                    .is_ok_and(|whole| whole == observed)
            );
        }
        (Err(observing), Err(expected)) => {
            assert_eq!(format!("{observing:?}"), format!("{expected:?}"));
        }
        _ => panic!("extraction succeeded only with or without an observer"),
    }
});

/// What a `Chk` exposes, as Debug output (strings decoded, since `StringsChunk`'s Debug output
/// includes the bytes it shares with the `Chk`).
fn fingerprint(chk: &broodmap::Chk) -> Vec<String> {
    let mut index: Vec<_> = chk
        .chunks()
        .iter()
        .map(|(tag, chunks)| {
            let spans: Vec<_> = chunks.iter().map(|c| (c.offset, c.length)).collect();
            (*tag, spans)
        })
        .collect();
    index.sort();
    let strings = chk.strings();
    let decoded: Vec<_> = (0..strings.inner.max_len.min(256))
        .map(|i| strings.get(StringId(i)))
        .collect();
    vec![
        format!("{index:?}"),
        format!("{:?}", strings.encoding),
        format!("{decoded:?}"),
        format!("{:?}", chk.scenario_props()),
        format!("{:?}", chk.raw_triggers()),
        format!("{:?}", chk.terrain()),
        format!("{:?}", chk.placed_units()),
    ]
}

/// Touches every public lazy accessor on `Chk`, discarding results. Mirrors the accessor sweep in
/// `chk_parse.rs`, but reached via the full MPQ -> CHK extraction pipeline instead of raw CHK
/// bytes.
fn exercise_lazy_accessors(chk: &broodmap::Chk) {
    let strings = chk.strings();
    for i in 0..32u32 {
        let _ = strings.get(StringId::from(i));
    }

    let _ = chk.format_version();
    let _ = chk.width();
    let _ = chk.height();
    let _ = chk.tileset();
    let _ = chk.scenario_props();
    let _ = chk.force_settings();
    let _ = chk.raw_triggers();
    let _ = chk.uses_eud();
    let _ = chk.trigger_action_stats();
    let _ = chk.raw_briefing();
    let _ = chk.terrain();
    let _ = chk.sprites();
    let _ = chk.placed_units();
    let _ = chk.player_types();
    let _ = chk.player_races();
    let _ = chk.player_colors();
}
