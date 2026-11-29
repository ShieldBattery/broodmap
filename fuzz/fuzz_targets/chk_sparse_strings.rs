#![no_main]

//! A strings chunk over 1 MiB is kept sparsely: only its string table and the strings it points
//! to. CI limits inputs to 64 KiB, so this builds such a chunk from the input instead of reading
//! one out of it: the input is the start of the chunk (where its table and strings are), and the
//! rest is filler chosen by a few header bytes, then it's streamed through a `ChkParser` and
//! compared with the whole-buffer reference, which keeps the chunk whole.

use std::collections::HashSet;
use std::sync::Arc;

use broodmap::chk::strings::{RawStringsChunk, StringId, StringsChunk};
use broodmap::{Chk, ChkParser, ResourceLimits};
use libfuzzer_sys::fuzz_target;

/// The parser keeps strings chunks declared longer than this sparsely.
const THRESHOLD: usize = 1 << 20;
/// How the header at the start of the input is laid out.
const HEADER_LEN: usize = 16;

fuzz_target!(|data: &[u8]| {
    let Some((header, rest)) = data.split_first_chunk::<HEADER_LEN>() else {
        return;
    };
    let u16_at = |i: usize| usize::from(u16::from_le_bytes([header[i], header[i + 1]]));
    let u32_at =
        |i: usize| u32::from_le_bytes([header[i], header[i + 1], header[i + 2], header[i + 3]]);
    let flags = header[0];
    let extended = flags & 1 != 0;
    let declared = THRESHOLD + 1 + u16_at(1);
    // Filler with a NUL every so often, or none at all
    let filler = header[3];
    let nul_every = if flags & 2 != 0 { u16_at(4).max(1) } else { 0 };
    let present = if flags & 4 != 0 {
        u32_at(6) as usize % (declared + 1)
    } else {
        declared
    };
    // The input after the header is the start of the chunk, and past `prefix_len`, bytes placed
    // at `extra_at`, deep in the filler
    let prefix_len = u16_at(10).min(rest.len());
    let (prefix, extra) = rest.split_at(prefix_len);
    let extra_at = (u32_at(12) as usize % declared).min(declared - extra.len().min(declared));
    // Piece sizes from single bytes up to a MiB or so
    let piece_shift = [0, 2, 4, 6, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 20][usize::from(flags >> 4)];

    let mut chunk = vec![filler; declared];
    if nul_every > 0 {
        for byte in chunk.iter_mut().skip(nul_every - 1).step_by(nul_every) {
            *byte = 0;
        }
    }
    chunk[..prefix.len().min(declared)].copy_from_slice(&prefix[..prefix.len().min(declared)]);
    if flags & 8 != 0 {
        let extra = &extra[..extra.len().min(declared - extra_at)];
        chunk[extra_at..extra_at + extra.len()].copy_from_slice(extra);
    }

    let tag: &[u8; 4] = if extended { b"STRx" } else { b"STR " };
    let mut chk = Vec::with_capacity(present + 64);
    for (tag, contents) in [
        (b"VER ", &206u16.to_le_bytes()[..]),
        (b"DIM ", &[64, 0, 64, 0][..]),
        (b"ERA ", &0u16.to_le_bytes()[..]),
    ] {
        chk.extend_from_slice(tag);
        chk.extend_from_slice(&(contents.len() as i32).to_le_bytes());
        chk.extend_from_slice(contents);
    }
    chk.extend_from_slice(tag);
    chk.extend_from_slice(&(declared as i32).to_le_bytes());
    chk.extend_from_slice(&chunk[..present]);
    drop(chunk);

    // Pieces sized by the input
    let limits = ResourceLimits::default();
    let mut parser = ChkParser::new(None, &limits);
    let mut sizes = prefix.iter().chain(header).copied().cycle();
    let mut position = 0;
    let mut fed = Ok(());
    while position < chk.len() && fed.is_ok() {
        let size = ((usize::from(sizes.next().unwrap_or(0)) + 1) << piece_shift) >> 8;
        let end = chk.len().min(position + size.max(1));
        fed = parser.feed(&chk[position..end]);
        position = end;
    }
    let streamed = fed.and_then(|()| parser.finish());
    let reference = Chk::from_whole_buffer_with_limits(chk, None, &limits);

    let (streamed, reference) = match (streamed, reference) {
        (Ok(streamed), Ok(reference)) => (streamed, reference),
        (Err(streamed), Err(reference)) => {
            assert_eq!(format!("{streamed:?}"), format!("{reference:?}"));
            return;
        }
        (streamed, reference) => panic!(
            "streamed: {:?}, reference: {:?}",
            streamed.err(),
            reference.err()
        ),
    };
    let strings_chunk = &streamed.chunks()[tag];
    assert!(strings_chunk.iter().all(|chunk| chunk.kept_sparsely()));
    assert_eq!(streamed.chunk_data(tag.into()), None);

    let (a, e) = (&streamed.strings().inner, &reference.strings().inner);
    assert_eq!(
        (a.data.kind, a.max_len, a.data.bytes_len()),
        (e.data.kind, e.max_len, e.data.bytes_len())
    );
    // The first and last ids (and one past the end), and some the input picks
    const SAMPLE: usize = 64;
    let mut ids: Vec<usize> = (0..SAMPLE.min(e.max_len + 1)).collect();
    ids.extend(e.max_len.saturating_sub(SAMPLE)..=e.max_len);
    ids.extend(
        extra
            .chunks_exact(4)
            .take(SAMPLE)
            .map(|b| u32::from_le_bytes([b[0], b[1], b[2], b[3]]) as usize % (e.max_len + 2)),
    );
    let ids: HashSet<StringId> = ids.into_iter().map(StringId).collect();
    let mut total_len = 0;
    for &id in &ids {
        let expected = e.get_raw_bytes(id);
        assert!(a.get_raw_bytes(id) == expected, "{id:?}");
        total_len += expected.map_or(0, <[u8]>::len);
    }
    // Detection decodes every string it's given, which for long unterminated strings is slow
    // enough to drown out everything else
    if total_len <= 8 << 20 {
        assert_same_detection(a, e, ids);
    }
});

/// Asserts that encoding detection over `ids` picks the same encoding for both, and decodes them
/// the same.
fn assert_same_detection(
    actual: &Arc<RawStringsChunk>,
    expected: &Arc<RawStringsChunk>,
    ids: HashSet<StringId>,
) {
    let actual = StringsChunk::with_auto_encoding(Arc::clone(actual), ids.clone());
    let expected = StringsChunk::with_auto_encoding(Arc::clone(expected), ids.clone());
    assert_eq!(actual.encoding, expected.encoding);
    for id in ids {
        assert!(actual.get(id) == expected.get(id), "{id:?}");
    }
}
