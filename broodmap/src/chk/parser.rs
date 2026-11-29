use std::fmt::{Debug, Formatter};
use std::sync::Arc;

use crate::chk::chunk_type::{ChunkTag, ChunkType};
use crate::chk::strings::StringEncoding;
use crate::chk::{Chk, ChkChunk, ChkError, ChunkMap, index_chunk, preflight_merged_chunk_sizes};
use crate::limits::{
    Resource, ResourceLimitError, ResourceLimits, allocation_error, ensure_within,
};

/// Parses a CHK as its bytes arrive, keeping only the data of the chunks it indexes.
///
/// Feed it the CHK in order with [ChkParser::feed], in pieces of any size, then call
/// [ChkParser::finish] to get the [Chk]. The result is the same as [Chk::from_bytes_with_limits]
/// gives for the same bytes, but the CHK never has to be in memory whole: a parse costs about what
/// it keeps, not the CHK's size.
///
/// Bytes the parser has no use for (the data of chunks too short to be indexed, or past their
/// type's maximum size) don't need to be fed at all: [ChkParser::skippable] says how many of the
/// upcoming bytes are like that, and [ChkParser::skip] passes over them.
///
/// Some protected maps have jump chunks that move the read position back to data already passed,
/// which a stream can't follow. The parser reports [ChkError::NeedsRandomAccess] when it reaches
/// one, and the CHK has to be parsed from a buffer holding all of it instead (which
/// [Chk::from_bytes_with_limits] does).
///
/// [ResourceLimits::max_chk_bytes] bounds how many bytes may be fed and skipped in total, and
/// [ResourceLimits::max_chk_retained_bytes] how many of them may be kept. After an error other
/// than [ChkError::SkippedTooMuch] the parser should be dropped: further calls won't panic, but
/// what they return is meaningless.
pub struct ChkParser {
    limits: ResourceLimits,
    str_encoding: Option<StringEncoding>,
    state: State,
    /// How many bytes of the CHK have been fed or skipped, which is also the file offset of the
    /// next one.
    position: usize,
    visited_chunks: usize,
    chunks: ChunkMap,
    /// The data of every indexed chunk, one after another in the order they arrived.
    store: Vec<u8>,
}

enum State {
    /// Reading a chunk header, of which `filled` bytes have arrived.
    Header { header: [u8; 8], filled: usize },
    /// Inside the data of a chunk whose header declared at least one byte.
    Body(Body),
}

/// A chunk whose data is arriving.
struct Body {
    tag: ChunkTag,
    chunk_type: ChunkType,
    /// The file offset of the chunk's data.
    offset: usize,
    /// The length its header declares. The end of the CHK can cut it short.
    declared: usize,
    /// How much of its data has been fed or skipped.
    received: usize,
    /// Where its kept data starts in the store.
    store_offset: usize,
    retention: Retention,
}

impl Body {
    fn remaining(&self) -> usize {
        self.declared - self.received
    }

    /// The run of upcoming bytes that starts the rest of this chunk's data, capped to what's left
    /// of it.
    fn next_run(&self) -> Run {
        let run = self.retention.next_run(self.received);
        Run {
            len: run.len.min(self.remaining()),
            ..run
        }
    }
}

/// What the parser does with a chunk's data. This is decided once per chunk, when its header
/// arrives, and the walk over the chunk structure only asks it which bytes to keep, so how much of
/// a chunk is kept can change (e.g. keeping only the parts of a huge strings chunk that hold
/// strings) without touching the rest of the parser.
#[derive(Clone, Copy, Debug)]
enum Retention {
    /// Keep the first `len` bytes of the data and discard the rest.
    Prefix { len: usize },
    /// Discard all of the data.
    Discard,
}

impl Retention {
    fn for_chunk(chunk_type: ChunkType, declared: usize) -> Self {
        // The end of the CHK can only make a chunk shorter than its header says, so one declared
        // shorter than its type's minimum is never indexed (BW ignores those).
        if chunk_type.min_size().is_some_and(|min| declared < min) {
            return Retention::Discard;
        }
        // Data past a type's maximum size isn't indexed either; whatever is shorter than it might
        // be, until the chunk ends.
        Retention::Prefix {
            len: chunk_type
                .max_size()
                .map_or(declared, |max| declared.min(max)),
        }
    }

    /// The run of bytes starting `received` bytes into the chunk's data. Never empty.
    fn next_run(self, received: usize) -> Run {
        match self {
            Retention::Prefix { len } if received < len => Run {
                keep: true,
                len: len - received,
            },
            Retention::Prefix { .. } | Retention::Discard => Run {
                keep: false,
                len: usize::MAX,
            },
        }
    }
}

/// A stretch of chunk data that is all kept or all discarded.
#[derive(Clone, Copy, Debug)]
struct Run {
    keep: bool,
    len: usize,
}

impl ChkParser {
    /// Creates a parser for a CHK that hasn't started arriving yet.
    ///
    /// If `str_encoding` is [None], the string encoding of the resulting [Chk] will be detected
    /// automatically, as with [Chk::from_bytes].
    pub fn new(str_encoding: Option<StringEncoding>, limits: &ResourceLimits) -> Self {
        Self {
            limits: *limits,
            str_encoding,
            state: State::new_header(),
            position: 0,
            visited_chunks: 0,
            chunks: ChunkMap::new(),
            store: Vec::new(),
        }
    }

    /// Takes the next bytes of the CHK. They can come in pieces of any size, including empty ones.
    ///
    /// Bytes the parser doesn't keep (see [ChkParser::skippable]) can be fed too; they're only
    /// counted.
    pub fn feed(&mut self, mut bytes: &[u8]) -> Result<(), ChkError> {
        self.count_bytes(bytes.len())?;
        while !bytes.is_empty() {
            match &mut self.state {
                State::Header { header, filled } => {
                    let len = (header.len() - *filled).min(bytes.len());
                    let (piece, rest) = bytes.split_at(len);
                    header[*filled..*filled + len].copy_from_slice(piece);
                    *filled += len;
                    self.position += len;
                    bytes = rest;
                    if *filled == header.len() {
                        let header = *header;
                        self.start_chunk(header)?;
                    }
                }
                State::Body(body) => {
                    let run = body.next_run();
                    let len = run.len.min(bytes.len());
                    let (piece, rest) = bytes.split_at(len);
                    if run.keep {
                        retain(&mut self.store, piece, self.limits.max_chk_retained_bytes)?;
                    }
                    self.advance_body(len)?;
                    bytes = rest;
                }
            }
        }
        Ok(())
    }

    /// How many of the upcoming bytes the parser will ignore: it's in the data of a chunk, and
    /// none of what's left of it until then is kept. They can be fed as usual or passed over with
    /// [ChkParser::skip].
    pub fn skippable(&self) -> usize {
        match &self.state {
            State::Header { .. } => 0,
            State::Body(body) => {
                let run = body.next_run();
                if run.keep { 0 } else { run.len }
            }
        }
    }

    /// Passes over the next `len` bytes of the CHK without them being fed. `len` can be at most
    /// [ChkParser::skippable], or this fails with [ChkError::SkippedTooMuch] and leaves the
    /// parser as it was.
    pub fn skip(&mut self, len: usize) -> Result<(), ChkError> {
        let skippable = self.skippable();
        if len > skippable {
            return Err(ChkError::SkippedTooMuch {
                requested: len,
                skippable,
            });
        }
        if len == 0 {
            return Ok(());
        }
        self.count_bytes(len)?;
        self.advance_body(len)
    }

    /// Ends the CHK, returning the parsed [Chk].
    pub fn finish(self) -> Result<Chk, ChkError> {
        let str_encoding = self.str_encoding;
        let (store, chunks) = self.finish_chunks()?;
        Chk::from_parts(Arc::new(store), chunks, str_encoding)
    }

    /// Ends the CHK, returning the store and the chunk index pointing into it.
    fn finish_chunks(mut self) -> Result<(Vec<u8>, ChunkMap), ChkError> {
        match std::mem::replace(&mut self.state, State::new_header()) {
            // BW only reads a header while at least 8 bytes are left, so a partial one at the end
            // is ignored
            State::Header { .. } => {}
            // A chunk whose header declares more data than the CHK has left gets whatever is left
            State::Body(body) => self.end_chunk(&body, body.received)?,
        }
        preflight_merged_chunk_sizes(&self.chunks, &self.limits)?;
        // The store grew in steps, so it can have a lot of spare capacity; a Chk can live a while
        self.store.shrink_to_fit();
        Ok((self.store, self.chunks))
    }

    /// Accounts for `len` more bytes of the CHK arriving, against `max_chk_bytes`.
    fn count_bytes(&self, len: usize) -> Result<(), ChkError> {
        let total = self
            .position
            .checked_add(len)
            .ok_or(ResourceLimitError::Exceeded {
                resource: Resource::ChkBytes,
                observed: usize::MAX,
                limit: self.limits.max_chk_bytes,
            })?;
        ensure_within(Resource::ChkBytes, total, self.limits.max_chk_bytes)?;
        Ok(())
    }

    /// Handles a complete chunk header, mirroring what `gather_chunk_map` does with one.
    fn start_chunk(&mut self, header: [u8; 8]) -> Result<(), ChkError> {
        self.visited_chunks =
            self.visited_chunks
                .checked_add(1)
                .ok_or(ResourceLimitError::Exceeded {
                    resource: Resource::ChkChunks,
                    observed: usize::MAX,
                    limit: self.limits.max_chk_chunks,
                })?;
        ensure_within(
            Resource::ChkChunks,
            self.visited_chunks,
            self.limits.max_chk_chunks,
        )?;
        self.state = State::new_header();

        let [t0, t1, t2, t3, l0, l1, l2, l3] = header;
        let tag = [t0, t1, t2, t3];
        let length = i32::from_le_bytes([l0, l1, l2, l3]);
        let Ok(declared) = usize::try_from(length) else {
            // A negative length makes this a jump chunk, which moves the read position back by
            // that much to reuse earlier data as later chunks. SC:R ignores jumps to before the
            // start of the file, and so does the whole-buffer walk, so those just continue after
            // the header. Any other one goes back to data this parser has already passed.
            if length.unsigned_abs() as usize <= self.position {
                return Err(ChkError::NeedsRandomAccess);
            }
            return Ok(());
        };

        let chunk_type = ChunkType::from(tag);
        let body = Body {
            tag,
            chunk_type,
            offset: self.position,
            declared,
            received: 0,
            store_offset: self.store.len(),
            retention: Retention::for_chunk(chunk_type, declared),
        };
        if declared == 0 {
            self.end_chunk(&body, 0)
        } else {
            self.state = State::Body(body);
            Ok(())
        }
    }

    /// Moves `len` bytes into the current chunk's data, which must have at least that many left,
    /// ending the chunk if that was the last of it. Keeping bytes is up to the caller.
    fn advance_body(&mut self, len: usize) -> Result<(), ChkError> {
        let State::Body(body) = &mut self.state else {
            return Ok(());
        };
        let len = len.min(body.remaining());
        body.received += len;
        self.position += len;
        if body.received == body.declared {
            let State::Body(body) = std::mem::replace(&mut self.state, State::new_header()) else {
                return Ok(());
            };
            self.end_chunk(&body, body.declared)?;
        }
        Ok(())
    }

    /// Indexes a chunk whose data turned out to be `length` bytes long (its declared length, unless
    /// the CHK ended first), or drops whatever was kept of it if it can't be indexed. These are the
    /// rules `gather_chunk_map` applies to a chunk's length once it's clamped to the file.
    fn end_chunk(&mut self, body: &Body, length: usize) -> Result<(), ChkError> {
        let indexed_length = if length == 0 && matches!(body.chunk_type, ChunkType::Custom(_)) {
            // Empty chunks with a tag BW doesn't handle are left out of the index (see the
            // comment in `gather_chunk_map` for why)
            None
        } else {
            let min_size = body.chunk_type.min_size().unwrap_or(length);
            let max_size = body.chunk_type.max_size().unwrap_or(length);
            (length >= min_size).then_some(length.min(max_size))
        };
        match indexed_length {
            Some(length) => {
                let chunk = ChkChunk {
                    offset: body.offset,
                    length,
                    store_offset: body.store_offset,
                };
                index_chunk(&mut self.chunks, body.tag, chunk, &self.limits)
            }
            None => {
                // Only a chunk cut short by the end of the CHK can have had data kept for it
                self.store.truncate(body.store_offset);
                Ok(())
            }
        }
    }
}

impl State {
    fn new_header() -> Self {
        State::Header {
            header: [0; 8],
            filled: 0,
        }
    }
}

impl Debug for ChkParser {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ChkParser")
            .field("position", &self.position)
            .field("visited_chunks", &self.visited_chunks)
            .field("indexed_tags", &self.chunks.len())
            .field("retained_bytes", &self.store.len())
            .field("skippable", &self.skippable())
            .finish_non_exhaustive()
    }
}

/// Appends `bytes` to the store, enforcing `limit` on its total length.
fn retain(store: &mut Vec<u8>, bytes: &[u8], limit: usize) -> Result<(), ChkError> {
    let new_len = store
        .len()
        .checked_add(bytes.len())
        .ok_or(ResourceLimitError::Exceeded {
            resource: Resource::ChkRetainedBytes,
            observed: usize::MAX,
            limit,
        })?;
    ensure_within(Resource::ChkRetainedBytes, new_len, limit)?;
    if store.capacity() - store.len() < bytes.len() {
        // Grow geometrically so appending stays amortized O(1), but not past the limit: the store
        // is what a parsed Chk costs in memory, and doubling a 100+ MB store would reserve far more
        // than the limit allows it to hold.
        let growth = bytes
            .len()
            .max(store.len().min(limit.saturating_sub(store.len())));
        store
            .try_reserve_exact(growth)
            .map_err(|_| allocation_error(Resource::ChkRetainedBytes, growth))?;
    }
    store.extend_from_slice(bytes);
    Ok(())
}

#[cfg(test)]
mod tests {
    use assert_ok::assert_ok;

    use super::*;
    use crate::chk::tests::{assert_same_outcome, chunk, minimal_chk_with_extra, outcome, spans};
    use crate::chk::{gather_chunk_map, read_chunk_data};

    /// Streams `data` through a parser in pieces of `piece_size`, returning its store and index.
    fn stream(
        data: &[u8],
        limits: &ResourceLimits,
        piece_size: usize,
    ) -> Result<(Vec<u8>, ChunkMap), ChkError> {
        let mut parser = ChkParser::new(None, limits);
        for piece in data.chunks(piece_size.max(1)) {
            parser.feed(piece)?;
        }
        parser.finish_chunks()
    }

    /// The tags of an index, sorted.
    fn tags(chunks: &ChunkMap) -> Vec<ChunkTag> {
        let mut tags: Vec<_> = chunks.keys().copied().collect();
        tags.sort();
        tags
    }

    /// Asserts that streaming `data` in pieces of several sizes indexes the same chunks with the
    /// same data as `gather_chunk_map`, or fails with the same error, and returns its index.
    fn assert_streams_like_reference(
        data: &[u8],
        limits: &ResourceLimits,
    ) -> Result<ChunkMap, ChkError> {
        let reference = gather_chunk_map(data, limits);
        for piece_size in [1, 3, 8, data.len()] {
            let context = format!("{piece_size} byte pieces");
            match (&reference, stream(data, limits, piece_size)) {
                (Ok(expected), Ok((store, actual))) => {
                    assert_eq!(tags(&actual), tags(expected), "{context}");
                    for tag in tags(expected) {
                        assert_eq!(spans(&actual[&tag]), spans(&expected[&tag]), "{context}");
                        let chunk_type = ChunkType::from(tag);
                        assert_eq!(
                            read_chunk_data(&store, &actual, chunk_type),
                            read_chunk_data(data, expected, chunk_type),
                            "{context}, {tag:?}"
                        );
                    }
                    // Nothing that isn't indexed is kept
                    let indexed: usize = actual.values().flatten().map(|c| c.length).sum();
                    assert_eq!(store.len(), indexed, "{context}");
                }
                (Err(expected), Err(actual)) => {
                    assert_eq!(format!("{actual:?}"), format!("{expected:?}"), "{context}");
                }
                (expected, actual) => {
                    panic!("{context}: got {actual:?}, expected {expected:?}")
                }
            }
        }
        reference
    }

    /// Asserts that a whole [Chk] parsed by streaming `data` is the same as the reference parse.
    fn assert_parses_like_reference(data: &[u8]) {
        let limits = ResourceLimits::default();
        let expected = outcome(Chk::from_whole_buffer_with_limits(
            data.to_vec(),
            None,
            &limits,
        ));
        for piece_size in [1, 7, data.len()] {
            let actual = outcome(
                stream(data, &limits, piece_size)
                    .and_then(|(store, chunks)| Chk::from_parts(Arc::new(store), chunks, None)),
            );
            assert_same_outcome(&actual, &expected, &format!("{piece_size} byte pieces"));
        }
    }

    fn header(tag: &[u8; 4], length: i32) -> Vec<u8> {
        [&tag[..], &length.to_le_bytes()].concat()
    }

    fn resource(error: &ChkError) -> Option<Resource> {
        match error {
            ChkError::ResourceLimit(ResourceLimitError::Exceeded { resource, .. }) => {
                Some(*resource)
            }
            _ => None,
        }
    }

    #[test]
    fn final_chunk_cut_short_by_the_end_of_the_data() {
        let limits = ResourceLimits::default();
        let base = minimal_chk_with_extra(&[]);
        let data_offset = base.len() + 8;
        // (tag, declared length, bytes present, indexed length)
        let cases: [(&[u8; 4], i32, usize, Option<usize>); 7] = [
            // Long enough for its type's minimum even though it's cut short
            (b"UNIT", 100, 50, Some(50)),
            (b"OWNR", 20, 12, Some(12)),
            (b"OWNR", 20, 16, Some(12)),
            (b"WHAT", 10, 3, Some(3)),
            // Too short once cut off, though its header says it's long enough
            (b"OWNR", 20, 5, None),
            // Cut off entirely: empty, which is only indexed for a known type
            (b"UNIT", 10, 0, Some(0)),
            (b"WHAT", 10, 0, None),
        ];
        for (tag, declared, present, indexed) in cases {
            let mut data = base.clone();
            data.extend(header(tag, declared));
            data.extend((0..present).map(|i| i as u8));
            let chunks = assert_ok!(assert_streams_like_reference(&data, &limits));
            let expected = indexed.map(|length| vec![(data_offset, length)]);
            assert_eq!(
                chunks.get(tag).map(|c| spans(c.as_slice())),
                expected,
                "{tag:?} {declared} {present}"
            );
            assert_parses_like_reference(&data);
        }
    }

    #[test]
    fn trailing_bytes_shorter_than_a_header_are_ignored() {
        for trailing in 1..=7 {
            let mut data = minimal_chk_with_extra(&chunk(*b"UNIT", b"abc"));
            data.extend_from_slice(&b"MASKxyz"[..trailing]);
            let chunks = assert_ok!(assert_streams_like_reference(
                &data,
                &ResourceLimits::default()
            ));
            assert!(!chunks.contains_key(b"MASK"));
            assert_parses_like_reference(&data);
        }
    }

    #[test]
    fn out_of_bounds_jump_chunks_are_ignored() {
        let base = minimal_chk_with_extra(&[]);
        // Each jumps to before the start of the file: one byte too far, and as far as possible
        for jump in [-(base.len() as i32 + 9), i32::MIN] {
            let data = [base.clone(), header(b"JUMP", jump), chunk(*b"MASK", b"abc")].concat();
            let mut parser = ChkParser::new(None, &ResourceLimits::default());
            assert_ok!(parser.feed(&data));
            let chunks = assert_ok!(assert_streams_like_reference(
                &data,
                &ResourceLimits::default()
            ));
            assert_eq!(spans(&chunks[b"MASK"]), [(base.len() + 16, 3)]);
            assert_parses_like_reference(&data);
        }
    }

    #[test]
    fn in_bounds_jump_chunks_need_random_access() {
        let base = minimal_chk_with_extra(&[]);
        // Back to the start of the file, and back onto the jump chunk's own header
        for jump in [-(base.len() as i32 + 8), -8] {
            let data = [base.clone(), header(b"JUMP", jump), chunk(*b"MASK", b"abc")].concat();
            for piece_size in [1, 5, data.len()] {
                let result = stream(&data, &ResourceLimits::default(), piece_size);
                assert!(
                    matches!(result, Err(ChkError::NeedsRandomAccess)),
                    "{jump}, {piece_size}: {result:?}"
                );
            }
            // The whole-buffer path follows it
            let expected = outcome(Chk::from_whole_buffer_with_limits(
                data.clone(),
                None,
                &ResourceLimits::default(),
            ));
            assert!(expected.is_ok());
            let actual = outcome(Chk::from_bytes(data, None));
            assert_same_outcome(&actual, &expected, &format!("{jump}"));
        }
    }

    #[test]
    fn data_past_a_types_maximum_size_is_not_kept() {
        let mut ownr = [6u8; 12].to_vec();
        ownr.extend_from_slice(&[9; 4]);
        let mut mtxm = vec![1u8; 256 * 256 * 2];
        mtxm.extend_from_slice(&[2; 100]);
        let data =
            minimal_chk_with_extra(&[chunk(*b"OWNR", &ownr), chunk(*b"MTXM", &mtxm)].concat());
        let chunks = assert_ok!(assert_streams_like_reference(
            &data,
            &ResourceLimits::default()
        ));
        assert_eq!(chunks[b"OWNR"][0].length, 12);
        assert_eq!(chunks[b"MTXM"][0].length, 256 * 256 * 2);
        assert_parses_like_reference(&data);
    }

    #[test]
    fn empty_chunks_with_unknown_tags_are_not_indexed() {
        let data = minimal_chk_with_extra(
            &[
                vec![0; 8 * 5],
                chunk(*b"WHAT", &[]),
                chunk(*b"WHAT", b"a"),
                chunk(*b"IVER", &[]),
            ]
            .concat(),
        );
        let chunks = assert_ok!(assert_streams_like_reference(
            &data,
            &ResourceLimits::default()
        ));
        assert!(!chunks.contains_key(b"\0\0\0\0"));
        assert_eq!(chunks[b"WHAT"].len(), 1);
        assert_eq!(chunks[b"IVER"].len(), 1);
        assert_parses_like_reference(&data);
    }

    #[test]
    fn data_that_is_not_kept_can_be_skipped() {
        let limits = ResourceLimits::default();
        let base = minimal_chk_with_extra(&[]);
        let mut ownr = [6u8; 12].to_vec();
        ownr.extend_from_slice(&[9; 4]);
        let rest = [
            // Shorter than the type's minimum: none of it is kept
            chunk(*b"SIDE", &[1; 8]),
            // Longer than the type's maximum: the last 4 bytes aren't kept
            chunk(*b"OWNR", &ownr),
            chunk(*b"MASK", b"abc"),
        ]
        .concat();
        let data = [base.clone(), rest.clone()].concat();
        let expected = outcome(Chk::from_whole_buffer_with_limits(
            data.clone(),
            None,
            &limits,
        ));

        let mut parser = ChkParser::new(None, &limits);
        assert_ok!(parser.feed(&base));
        // Nothing can be skipped in a header
        assert_eq!(parser.skippable(), 0);
        assert!(matches!(
            parser.skip(1),
            Err(ChkError::SkippedTooMuch {
                requested: 1,
                skippable: 0
            })
        ));
        assert_ok!(parser.skip(0));

        assert_ok!(parser.feed(&rest[..8]));
        assert_eq!(parser.skippable(), 8);
        assert!(matches!(
            parser.skip(9),
            Err(ChkError::SkippedTooMuch {
                requested: 9,
                skippable: 8
            })
        ));
        // Bytes that could be skipped can be fed instead
        assert_ok!(parser.skip(3));
        assert_eq!(parser.skippable(), 5);
        assert_ok!(parser.feed(&rest[11..13]));
        assert_eq!(parser.skippable(), 3);
        assert_ok!(parser.skip(3));

        assert_ok!(parser.feed(&rest[16..24]));
        assert_eq!(parser.skippable(), 0);
        assert_ok!(parser.feed(&rest[24..36]));
        assert_eq!(parser.skippable(), 4);
        assert_ok!(parser.skip(4));
        assert_eq!(parser.skippable(), 0);
        assert_ok!(parser.feed(&rest[40..]));

        let actual = outcome(parser.finish());
        assert_same_outcome(&actual, &expected, "skipping");
    }

    #[test]
    fn total_bytes_limit_counts_fed_and_skipped_bytes() {
        let data = minimal_chk_with_extra(&chunk(*b"SIDE", &[1; 8]));
        let limits = ResourceLimits {
            max_chk_bytes: data.len() - 1,
            ..ResourceLimits::trusted()
        };
        let reference = Chk::from_whole_buffer_with_limits(data.clone(), None, &limits);
        assert_eq!(resource(&reference.unwrap_err()), Some(Resource::ChkBytes));

        let error = stream(&data, &limits, 5).unwrap_err();
        assert_eq!(resource(&error), Some(Resource::ChkBytes));

        let mut parser = ChkParser::new(None, &limits);
        assert_ok!(parser.feed(&data[..data.len() - 8]));
        let error = parser.skip(8).unwrap_err();
        assert!(
            matches!(
                error,
                ChkError::ResourceLimit(ResourceLimitError::Exceeded {
                    resource: Resource::ChkBytes,
                    observed,
                    limit,
                }) if observed == data.len() && limit == data.len() - 1
            ),
            "{error:?}"
        );
    }

    #[test]
    fn chunk_limits_match_the_reference() {
        let data = minimal_chk_with_extra(
            &[
                chunk(*b"UNIT", b"abc"),
                chunk(*b"UNIT", b"def"),
                header(b"JUMP", -1_000_000),
                chunk(*b"UNIT", b"ghi"),
            ]
            .concat(),
        );
        let cases = [
            (
                ResourceLimits {
                    max_chk_chunks: 6,
                    ..ResourceLimits::trusted()
                },
                Resource::ChkChunks,
            ),
            (
                ResourceLimits {
                    max_chk_chunks_per_tag: 2,
                    ..ResourceLimits::trusted()
                },
                Resource::ChkChunksPerTag,
            ),
            (
                ResourceLimits {
                    max_merged_chunk_bytes: 8,
                    ..ResourceLimits::trusted()
                },
                Resource::MergedChunkBytes,
            ),
        ];
        for (limits, expected) in cases {
            let error = assert_streams_like_reference(&data, &limits).unwrap_err();
            assert_eq!(resource(&error), Some(expected));
        }
        // And each of them can be met exactly
        let exact = ResourceLimits {
            max_chk_chunks: 8,
            max_chk_chunks_per_tag: 3,
            max_merged_chunk_bytes: 9,
            ..ResourceLimits::trusted()
        };
        assert_ok!(assert_streams_like_reference(&data, &exact));
    }

    #[test]
    fn retained_bytes_limit_matches_the_reference() {
        let data = minimal_chk_with_extra(&chunk(*b"UNIT", &[7; 100]));
        // Less than what's indexed, which the reference keeps along with the rest of the CHK
        let limits = ResourceLimits {
            max_chk_retained_bytes: 100,
            ..ResourceLimits::trusted()
        };
        let reference = Chk::from_whole_buffer_with_limits(data.clone(), None, &limits);
        assert_eq!(
            resource(&reference.unwrap_err()),
            Some(Resource::ChkRetainedBytes)
        );
        for piece_size in [1, 64, data.len()] {
            let error = stream(&data, &limits, piece_size).unwrap_err();
            assert!(
                matches!(
                    error,
                    ChkError::ResourceLimit(ResourceLimitError::Exceeded {
                        resource: Resource::ChkRetainedBytes,
                        observed: 101..,
                        limit: 100,
                    })
                ),
                "{error:?}"
            );
        }

        // Only what's kept counts: the indexed data fits, though the CHK doesn't
        let indexed = data.len() - 8 * 5;
        let limits = ResourceLimits {
            max_chk_retained_bytes: indexed,
            ..ResourceLimits::trusted()
        };
        let (store, _) = assert_ok!(stream(&data, &limits, 7));
        assert_eq!(store.len(), indexed);
        let error = Chk::from_whole_buffer_with_limits(data, None, &limits).unwrap_err();
        assert_eq!(resource(&error), Some(Resource::ChkRetainedBytes));
    }

    #[test]
    fn data_cut_short_below_the_minimum_is_dropped_from_the_store() {
        let mut data = minimal_chk_with_extra(&[]);
        let kept = data.len() - 8 * 4;
        data.extend(header(b"UNIx", 4168));
        data.extend_from_slice(&[1; 4000]);
        let (store, chunks) = assert_ok!(stream(&data, &ResourceLimits::default(), 512));
        assert!(!chunks.contains_key(b"UNIx"));
        assert_eq!(store.len(), kept);
    }
}
