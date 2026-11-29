#![no_main]

use broodmap::chk::ChkError;
use broodmap::chk::chunk_type::ChunkType;
use broodmap::chk::strings::StringId;
use broodmap::{Chk, ChkParser, ResourceLimits};
use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    // Auto-detect the string encoding (`None`) -- this is the more interesting/complex path
    // versus a fixed encoding, since it inspects string contents across several chunks.
    if let Ok(chk) = Chk::from_bytes(data.to_vec(), None) {
        exercise_lazy_accessors(&chk);
    }

    // The push parser has to agree with the whole-buffer walk it replaces, however the CHK is
    // split up and whichever of its ignored bytes are skipped rather than fed.
    let limits = ResourceLimits::default();
    match stream(data, &limits) {
        // `Chk::from_bytes` above falls back to the whole-buffer walk for these
        Err(ChkError::NeedsRandomAccess) => {}
        streamed => {
            let reference = Chk::from_whole_buffer_with_limits(data.to_vec(), None, &limits);
            assert_eq!(fingerprint(&streamed), fingerprint(&reference));
        }
    }
});

/// Feeds `data` to a [ChkParser] in pieces whose sizes come from the input itself, sometimes
/// skipping bytes the parser says it will ignore instead of feeding them.
fn stream(data: &[u8], limits: &ResourceLimits) -> Result<Chk, ChkError> {
    let mut parser = ChkParser::new(None, limits);
    let mut position = 0;
    let mut sizes = data.iter().copied().cycle();
    while position < data.len() {
        let byte = sizes.next().unwrap_or(1);
        let remaining = data.len() - position;
        let skippable = parser.skippable();
        if byte & 0x80 != 0 && skippable > 0 {
            // Skipping more than allowed is refused, and changes nothing
            assert!(matches!(
                parser.skip(skippable + 1),
                Err(ChkError::SkippedTooMuch { .. })
            ));
            let len = skippable.min(remaining).min(usize::from(byte & 0x7F).max(1));
            parser.skip(len)?;
            position += len;
            continue;
        }
        let len = usize::from(byte % 61);
        if len == 0 {
            parser.feed(&[])?;
        }
        let len = len.clamp(1, remaining);
        parser.feed(&data[position..position + len])?;
        position += len;
    }
    parser.finish()
}

/// Everything a [Chk] exposes, as Debug output, or the error's. Strings are compared decoded,
/// since `StringsChunk`'s Debug output includes the bytes it shares with the [Chk].
fn fingerprint(result: &Result<Chk, ChkError>) -> Result<Vec<String>, String> {
    let chk = result.as_ref().map_err(|e| format!("{e:?}"))?;
    let mut out = Vec::new();
    let mut index: Vec<_> = chk
        .chunks()
        .iter()
        .map(|(tag, chunks)| {
            let spans: Vec<_> = chunks.iter().map(|c| (c.offset, c.length)).collect();
            (*tag, spans)
        })
        .collect();
    index.sort();
    for (tag, _) in &index {
        out.push(format!("{tag:?}: {:?}", chk.chunk_data(ChunkType::from(tag))));
    }
    out.push(format!("{index:?}"));

    let strings = chk.strings();
    out.push(format!(
        "{:?}",
        (
            strings.encoding,
            strings.inner.data.kind,
            strings.inner.max_len,
            strings.inner.data.bytes_len()
        )
    ));
    for i in 0..strings.inner.max_len.min(256) {
        out.push(format!("{:?}", strings.get(StringId(i))));
    }
    out.push(format!("{:?}", chk.desired_encoding()));
    out.push(format!("{:?}", chk.format_version()));
    out.push(format!("{:?}", (chk.width(), chk.height(), chk.tileset())));
    out.push(format!("{:?}", chk.scenario_props()));
    out.push(format!("{:?}", chk.force_settings()));
    out.push(format!("{:?}", chk.raw_triggers()));
    out.push(format!("{:?}", chk.uses_eud()));
    out.push(format!("{:?}", chk.trigger_action_stats()));
    out.push(format!("{:?}", chk.raw_briefing()));
    out.push(format!("{:?}", chk.terrain()));
    out.push(format!("{:?}", chk.sprites()));
    out.push(format!("{:?}", chk.placed_units()));
    out.push(format!("{:?}", chk.player_types()));
    out.push(format!("{:?}", chk.player_races()));
    out.push(format!("{:?}", chk.player_colors()));
    Ok(out)
}

/// Touches every public lazy accessor on [Chk], discarding results. Parsing is lazy (each
/// accessor is backed by a `OnceLock`), so a successful `Chk::from_bytes` only proves the eagerly
/// parsed header chunks (VER/STR/STRx/DIM/ERA) are valid -- everything else is only exercised by
/// actually calling the accessor.
fn exercise_lazy_accessors(chk: &Chk) {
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
    for tag in chk.chunks().keys() {
        let _ = chk.chunk_data(ChunkType::from(tag));
    }
}
