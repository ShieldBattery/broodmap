use std::fmt::{Debug, Formatter};
use std::sync::Arc;

use crate::chk::chunk_type::{ChunkTag, ChunkType};
use crate::chk::strings::{KeptRun, StringEncoding};
use crate::chk::{
    Chk, ChkChunk, ChkError, ChunkMap, SparseChunk, SparseChunks, index_chunk,
    preflight_merged_chunk_sizes,
};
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
/// A strings chunk (`STR ` or `STRx`) declared longer than 1 MiB is kept sparsely: only its
/// string table and the strings that table points to. That's all its strings are read from, and
/// EUD maps keep 100+ MB of payload after them. [Chk::chunk_data] has no data for such a chunk.
///
/// Every byte of the CHK has to be fed, but bytes the parser has no use for (the data of chunks
/// too short to be indexed, or past their type's maximum size, or the parts of a sparsely kept
/// strings chunk that no string is in) cost only a constant amount of work per [ChkParser::feed]
/// call, not per byte.
///
/// Some CHKs can't be parsed this way, and the parser reports [ChkError::NeedsRandomAccess] when
/// it reaches the point where that's clear: jump chunks that move the read position back to data
/// already passed (which some protected maps have), and repeated strings chunks where one is kept
/// sparsely (BW merges them, which needs all of each one's data). Those have to be parsed from a
/// buffer holding all of the CHK instead (which [Chk::from_bytes_with_limits] does).
///
/// [ResourceLimits::max_chk_bytes] bounds how many bytes may be fed in total, and
/// [ResourceLimits::max_chk_retained_bytes] how many of them may be kept. After an error the
/// parser should be dropped: further calls won't panic, but what they return is meaningless.
pub struct ChkParser {
    limits: ResourceLimits,
    str_encoding: Option<StringEncoding>,
    state: State,
    /// How many bytes of the CHK have been fed, which is also the file offset of the next one.
    position: usize,
    visited_chunks: usize,
    chunks: ChunkMap,
    /// The data of every indexed chunk, one after another in the order they arrived.
    store: Vec<u8>,
    /// What was kept of each indexed chunk that was kept sparsely.
    sparse: SparseChunks,
}

/// What a finished parse produced, for [Chk::from_parts].
#[derive(Debug)]
struct Parsed {
    store: Vec<u8>,
    chunks: ChunkMap,
    sparse: SparseChunks,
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
    /// How much of its data has been fed.
    received: usize,
    /// Where its kept data starts in the store.
    store_offset: usize,
    retention: Retention,
}

impl Body {
    fn remaining(&self) -> usize {
        self.declared - self.received
    }

    /// The run of bytes that starts the rest of this chunk's data, capped to what's left of it.
    /// `upcoming` holds as many of the next bytes as have arrived, at least one.
    fn next_run(&self, upcoming: &[u8]) -> Run {
        let upcoming = &upcoming[..upcoming.len().min(self.remaining())];
        let run = self.retention.next_run(self.received, upcoming);
        Run {
            len: run.len.min(self.remaining()),
            ..run
        }
    }
}

/// Strings chunks declared longer than this are kept sparsely (see [SparseStrings]). Real maps'
/// string tables and strings fit in far less; the chunks over this are EUD maps that keep their
/// payload in the strings chunk, where no string reaches it. Smaller ones are kept whole, which
/// keeps ordinary maps on the simplest path.
pub(crate) const SPARSE_STRINGS_THRESHOLD: usize = 1 << 20;

/// What the parser does with a chunk's data. The kind of retention is decided once per chunk, when
/// its header arrives, and the walk over the chunk structure only asks it which bytes to keep and
/// tells it which it kept, so how much of a chunk is kept can depend on the chunk's own bytes
/// without touching the rest of the parser.
enum Retention {
    /// Keep the first `len` bytes of the data and discard the rest.
    Prefix { len: usize },
    /// Discard all of the data.
    Discard,
    /// Keep a large strings chunk's string table and the strings it points to.
    Sparse(Box<SparseStrings>),
}

impl Retention {
    fn for_chunk(chunk_type: ChunkType, declared: usize) -> Self {
        // The end of the CHK can only make a chunk shorter than its header says, so one declared
        // shorter than its type's minimum is never indexed (BW ignores those).
        if chunk_type.min_size().is_some_and(|min| declared < min) {
            return Retention::Discard;
        }
        let dim_size = match chunk_type {
            ChunkType::STR => Some(2),
            ChunkType::STRx => Some(4),
            _ => None,
        };
        if let Some(dim_size) = dim_size
            && declared > SPARSE_STRINGS_THRESHOLD
        {
            return Retention::Sparse(Box::new(SparseStrings::new(dim_size, declared)));
        }
        // Data past a type's maximum size isn't indexed either; whatever is shorter than it might
        // be, until the chunk ends.
        Retention::Prefix {
            len: chunk_type
                .max_size()
                .map_or(declared, |max| declared.min(max)),
        }
    }

    fn is_sparse(&self) -> bool {
        matches!(self, Retention::Sparse(_))
    }

    /// The run of bytes starting `received` bytes into the chunk's data, of which `upcoming` have
    /// arrived. Never empty if `upcoming` isn't.
    fn next_run(&self, received: usize, upcoming: &[u8]) -> Run {
        match self {
            Retention::Prefix { len } if received < *len => Run {
                keep: true,
                len: len - received,
            },
            Retention::Prefix { .. } | Retention::Discard => Run {
                keep: false,
                len: usize::MAX,
            },
            Retention::Sparse(sparse) => sparse.next_run(received, upcoming),
        }
    }

    /// Takes note of `piece`, `start` bytes into the chunk's data, having been kept. `chunk_kept`
    /// is everything kept of the chunk so far, `piece` included.
    fn kept(&mut self, start: usize, piece: &[u8], chunk_kept: &[u8]) -> Result<(), ChkError> {
        match self {
            Retention::Prefix { .. } | Retention::Discard => Ok(()),
            Retention::Sparse(sparse) => sparse.kept(start, piece, chunk_kept),
        }
    }
}

/// A stretch of chunk data that is all kept or all discarded.
#[derive(Clone, Copy, Debug)]
struct Run {
    keep: bool,
    len: usize,
}

/// Keeps only the parts of a strings chunk that strings can be read from: its table (the string
/// count and the offsets), and each string its offsets point to, through its terminating NUL.
/// Everything else is discarded.
///
/// What's kept is decided as the chunk arrives. The table comes first, so by the time it has
/// arrived every offset is known, and from then on the bytes until the next offset are discarded
/// in one run (unless a string is still waiting for its NUL), so the payload after the strings
/// costs no per-byte work. Lookups need the same answers they'd get from the
/// whole chunk (see [crate::chk::strings::RawStringsChunk]), which only ever reads offsets from
/// the table and strings from where those point to their first NUL (or the end of the data).
struct SparseStrings {
    dim_size: usize,
    declared: usize,
    /// The end of the table: until the count arrives, just the count.
    table_end: usize,
    /// How many of the table's dims (the count, then the offsets) have been read.
    dims_read: usize,
    /// The offsets read from the table that are within the declared length, sorted once the table
    /// is complete. Others can't be in bounds once the chunk ends.
    offsets: Vec<u32>,
    /// Once the table is complete, where in `offsets` the ones not yet reached start.
    next_offset: Option<usize>,
    /// Whether the bytes up to the next NUL belong to a string.
    in_string: bool,
    /// What has been kept, in the form the strings chunk data reads it in.
    runs: Vec<KeptRun>,
    /// How many bytes have been kept.
    kept: usize,
}

impl SparseStrings {
    fn new(dim_size: usize, declared: usize) -> Self {
        Self {
            dim_size,
            declared,
            table_end: dim_size,
            dims_read: 0,
            offsets: Vec::new(),
            next_offset: None,
            in_string: false,
            runs: Vec::new(),
            kept: 0,
        }
    }

    fn next_run(&self, received: usize, upcoming: &[u8]) -> Run {
        let Some(next) = self.next_offset.filter(|_| received >= self.table_end) else {
            // All of the table is kept. (Keeping a byte at a time if the table somehow ended
            // without being finished would still be correct, just slower.)
            return Run {
                keep: true,
                len: self.table_end.saturating_sub(received).max(1),
            };
        };
        let next_offset = self.offsets.get(next).map(|&offset| offset as usize);
        if self.in_string || next_offset.is_some_and(|offset| offset <= received) {
            // A string's bytes, through its NUL, whenever that arrives
            let len = upcoming
                .iter()
                .position(|&b| b == 0)
                .map_or(upcoming.len(), |nul| nul + 1);
            return Run { keep: true, len };
        }
        Run {
            keep: false,
            len: next_offset.map_or(usize::MAX, |offset| offset - received),
        }
    }

    fn kept(&mut self, start: usize, piece: &[u8], chunk_kept: &[u8]) -> Result<(), ChkError> {
        if piece.is_empty() {
            return Ok(());
        }
        // A run ends where the last one kept does, so contiguous bytes extend it
        let extends_last = self.runs.last().is_some_and(|last| {
            last.start as usize + (self.kept - last.kept_offset as usize) == start
        });
        if !extends_last {
            self.runs
                .try_reserve(1)
                .map_err(|_| allocation_error(Resource::ChkRetainedBytes, 1))?;
            // Both fit: they're within the declared length, which is at most `i32::MAX`
            self.runs.push(KeptRun {
                start: start as u32,
                kept_offset: self.kept as u32,
            });
        }
        self.kept += piece.len();

        match self.next_offset {
            None => self.read_table(chunk_kept),
            Some(next) => {
                // Pieces of a string end at its NUL, if it has arrived
                self.in_string = piece.last() != Some(&0);
                // Offsets into what was just kept start strings that end where this one does
                let end = start + piece.len();
                let passed = self
                    .offsets
                    .get(next..)
                    .unwrap_or_default()
                    .partition_point(|&offset| (offset as usize) < end);
                self.next_offset = Some(next + passed);
                Ok(())
            }
        }
    }

    /// Reads whatever table dims have arrived in `chunk_kept` (which is all table, from its
    /// start), and finishes the table once all of them have.
    fn read_table(&mut self, chunk_kept: &[u8]) -> Result<(), ChkError> {
        let dim_size = self.dim_size;
        while self.dims_read < self.table_end / dim_size {
            let dim_start = self.dims_read * dim_size;
            let Some(bytes) = chunk_kept.get(dim_start..dim_start + dim_size) else {
                return Ok(());
            };
            let value = match *bytes {
                [b0, b1] => usize::from(u16::from_le_bytes([b0, b1])),
                [b0, b1, b2, b3] => u32::from_le_bytes([b0, b1, b2, b3]) as usize,
                _ => return Ok(()),
            };
            if self.dims_read == 0 {
                // The count. Strings are read with an index below it, and that also fit in the
                // chunk after the count, which is all the offsets the table can have. The chunk's
                // real length is only known when it ends, but the CHK ending can only make it
                // shorter (and so the table shorter) than its header says.
                let fit = (self.declared - dim_size) / dim_size;
                self.table_end = dim_size * value.min(fit).max(1);
            } else if value < self.declared {
                self.offsets
                    .try_reserve(1)
                    .map_err(|_| allocation_error(Resource::ChkRetainedBytes, 1))?;
                // Fits: it's below the declared length
                self.offsets.push(value as u32);
            }
            self.dims_read += 1;
        }
        self.finish_table(chunk_kept);
        Ok(())
    }

    /// Starts on the strings after the table, all of whose offsets are now known.
    fn finish_table(&mut self, chunk_kept: &[u8]) {
        self.offsets.sort_unstable();
        let past_table = self
            .offsets
            .partition_point(|&offset| (offset as usize) < self.table_end);
        // A string that starts in the table but has no NUL before its end continues past it. If
        // any does, the one starting last does. (If the table somehow weren't all here, keeping
        // more than needed is still correct.)
        self.in_string = past_table
            .checked_sub(1)
            .and_then(|last| self.offsets.get(last))
            .is_some_and(|&last| {
                chunk_kept
                    .get(last as usize..self.table_end)
                    .is_none_or(|table_rest| !table_rest.contains(&0))
            });
        self.next_offset = Some(past_table);
    }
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
            sparse: SparseChunks::new(),
        }
    }

    /// Takes the next bytes of the CHK. They can come in pieces of any size, including empty ones.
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
                    let run = body.next_run(bytes);
                    let len = run.len.min(bytes.len());
                    let (piece, rest) = bytes.split_at(len);
                    if run.keep {
                        retain(&mut self.store, piece, self.limits.max_chk_retained_bytes)?;
                        let chunk_kept = self.store.get(body.store_offset..).unwrap_or_default();
                        body.retention.kept(body.received, piece, chunk_kept)?;
                    }
                    self.advance_body(len)?;
                    bytes = rest;
                }
            }
        }
        Ok(())
    }

    /// Ends the CHK, returning the parsed [Chk].
    pub fn finish(self) -> Result<Chk, ChkError> {
        let str_encoding = self.str_encoding;
        let Parsed {
            store,
            chunks,
            sparse,
        } = self.finish_chunks()?;
        Chk::from_parts(Arc::new(store), chunks, sparse, str_encoding)
    }

    /// Ends the CHK, returning the store and the chunk index pointing into it.
    fn finish_chunks(mut self) -> Result<Parsed, ChkError> {
        match std::mem::replace(&mut self.state, State::new_header()) {
            // BW only reads a header while at least 8 bytes are left, so a partial one at the end
            // is ignored
            State::Header { .. } => {}
            // A chunk whose header declares more data than the CHK has left gets whatever is left
            State::Body(body) => {
                let received = body.received;
                self.end_chunk(body, received)?;
            }
        }
        preflight_merged_chunk_sizes(&self.chunks, &self.limits)?;
        // The store grew in steps, so it can have a lot of spare capacity; a Chk can live a while
        self.store.shrink_to_fit();
        Ok(Parsed {
            store: self.store,
            chunks: self.chunks,
            sparse: self.sparse,
        })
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
        let retention = Retention::for_chunk(chunk_type, declared);
        // BW merges repeated strings chunks, which takes all of each one's data, but a strings
        // chunk kept sparsely only has some of it. The reference can merge them. This is
        // conservative about whether this chunk will be indexed: it might yet be cut too short.
        if matches!(chunk_type, ChunkType::STR | ChunkType::STRx)
            && !matches!(retention, Retention::Discard)
            && let Some(earlier) = self.chunks.get(&tag)
            && !earlier.is_empty()
            && (retention.is_sparse() || earlier.iter().any(|chunk| chunk.sparse))
        {
            return Err(ChkError::NeedsRandomAccess);
        }
        let body = Body {
            tag,
            chunk_type,
            offset: self.position,
            declared,
            received: 0,
            store_offset: self.store.len(),
            retention,
        };
        if declared == 0 {
            self.end_chunk(body, 0)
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
            let declared = body.declared;
            self.end_chunk(body, declared)?;
        }
        Ok(())
    }

    /// Indexes a chunk whose data turned out to be `length` bytes long (its declared length, unless
    /// the CHK ended first), or drops whatever was kept of it if it can't be indexed. These are the
    /// rules `gather_chunk_map` applies to a chunk's length once it's clamped to the file.
    fn end_chunk(&mut self, body: Body, length: usize) -> Result<(), ChkError> {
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
                let sparse = match body.retention {
                    Retention::Sparse(sparse) => {
                        let mut runs = sparse.runs;
                        runs.shrink_to_fit();
                        Some(SparseChunk {
                            kept_len: sparse.kept,
                            runs,
                        })
                    }
                    Retention::Prefix { .. } | Retention::Discard => None,
                };
                let chunk = ChkChunk {
                    offset: body.offset,
                    length,
                    store_offset: body.store_offset,
                    sparse: sparse.is_some(),
                };
                index_chunk(&mut self.chunks, body.tag, chunk, &self.limits)?;
                if let Some(sparse) = sparse {
                    self.sparse
                        .try_reserve(1)
                        .map_err(|_| allocation_error(Resource::ChkChunks, 1))?;
                    self.sparse.push((body.tag, sparse));
                }
                Ok(())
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
    use crate::chk::tests::{
        assert_same_outcome, assert_same_strings, chunk, minimal_chk_with_extra, outcome, spans,
        whole_buffer_limits,
    };
    use crate::chk::{gather_chunk_map, read_chunk_data};

    /// Streams `data` through a parser in pieces of `piece_size`, returning its store and index.
    fn stream(data: &[u8], limits: &ResourceLimits, piece_size: usize) -> Result<Parsed, ChkError> {
        let mut parser = ChkParser::new(None, limits);
        for piece in data.chunks(piece_size.max(1)) {
            parser.feed(piece)?;
        }
        parser.finish_chunks()
    }

    /// Streams `data` through a parser in pieces of `piece_size`, returning the [Chk].
    fn stream_chk(
        data: &[u8],
        limits: &ResourceLimits,
        piece_size: usize,
    ) -> Result<Chk, ChkError> {
        stream(data, limits, piece_size).and_then(|parsed| {
            Chk::from_parts(Arc::new(parsed.store), parsed.chunks, parsed.sparse, None)
        })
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
                (
                    Ok(expected),
                    Ok(Parsed {
                        store,
                        chunks: actual,
                        ..
                    }),
                ) => {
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
            let actual = outcome(stream_chk(data, &limits, piece_size));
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
    fn total_bytes_limit_counts_fed_bytes() {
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
        // The bytes of a chunk that isn't kept count all the same
        let error = parser.feed(&data[data.len() - 8..]).unwrap_err();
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
        let Parsed { store, .. } = assert_ok!(stream(&data, &limits, 7));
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
        let Parsed { store, chunks, .. } =
            assert_ok!(stream(&data, &ResourceLimits::default(), 512));
        assert!(!chunks.contains_key(b"UNIx"));
        assert_eq!(store.len(), kept);
    }

    /// Strings chunks over [SPARSE_STRINGS_THRESHOLD], compared against the whole-buffer
    /// reference, which keeps them whole.
    mod sparse_strings {
        use std::collections::HashSet;

        use super::*;
        use crate::chk::strings::{RawStringsChunk, StringId, StringsChunk};

        const THRESHOLD: usize = SPARSE_STRINGS_THRESHOLD;

        /// `VER `, `DIM ` and `ERA `: what a CHK needs besides a strings chunk.
        fn chk_without_strings() -> Vec<u8> {
            [
                chunk(*b"VER ", &206u16.to_le_bytes()),
                chunk(*b"DIM ", &[64, 0, 64, 0]),
                chunk(*b"ERA ", &0u16.to_le_bytes()),
            ]
            .concat()
        }

        fn tag(dim: usize) -> [u8; 4] {
            if dim == 2 { *b"STR " } else { *b"STRx" }
        }

        /// Writes `value` as a `dim`-byte table entry at index `index`, truncated to fit, if
        /// `data` is long enough to hold it.
        fn put_dim(data: &mut [u8], dim: usize, index: usize, value: u32) {
            if let Some(slot) = data.get_mut(index * dim..(index + 1) * dim) {
                slot.copy_from_slice(&value.to_le_bytes()[..dim]);
            }
        }

        /// A strings chunk's data, `len` bytes of `filler` (with a NUL ending every `nul_every`
        /// bytes, unless that's 0) with a table of `count` and `offsets` at its start, then each
        /// of `strings` written at its position (possibly over the table).
        fn strings_data(
            dim: usize,
            len: usize,
            count: u32,
            offsets: &[u32],
            (filler, nul_every): (u8, usize),
            strings: &[(usize, &[u8])],
        ) -> Vec<u8> {
            let mut data = vec![filler; len];
            if nul_every > 0 {
                for byte in data.iter_mut().skip(nul_every - 1).step_by(nul_every) {
                    *byte = 0;
                }
            }
            put_dim(&mut data, dim, 0, count);
            for (i, &offset) in offsets.iter().enumerate() {
                put_dim(&mut data, dim, i + 1, offset);
            }
            for &(at, bytes) in strings {
                data[at..at + bytes.len()].copy_from_slice(bytes);
            }
            data
        }

        /// A CHK whose strings chunk declares `declared` bytes and has the first `present` of
        /// `data` (the CHK ends there if that's fewer).
        fn chk_with_strings(dim: usize, declared: usize, data: &[u8], present: usize) -> Vec<u8> {
            assert!(present <= declared && present <= data.len());
            [
                chk_without_strings(),
                header(&tag(dim), declared as i32),
                data[..present].to_vec(),
            ]
            .concat()
        }

        /// Asserts that streaming `chk` in pieces of each of `piece_sizes` gives the same result
        /// as the reference, keeping its strings chunk sparsely if `sparse`.
        fn assert_matches_reference(
            chk: &[u8],
            piece_sizes: &[usize],
            sparse: bool,
            context: &str,
        ) {
            let reference =
                Chk::from_whole_buffer_with_limits(chk.to_vec(), None, &whole_buffer_limits());
            for &piece_size in piece_sizes {
                let context = format!("{context}, {piece_size} byte pieces");
                let actual = stream_chk(chk, &ResourceLimits::default(), piece_size);
                let (actual, expected) = match (actual, &reference) {
                    (Ok(actual), Ok(expected)) => (actual, expected),
                    (Err(actual), Err(expected)) => {
                        assert_eq!(format!("{actual:?}"), format!("{expected:?}"), "{context}");
                        continue;
                    }
                    (actual, expected) => panic!(
                        "{context}: got {:?}, expected {:?}",
                        actual.err(),
                        expected.as_ref().err()
                    ),
                };
                let mut actual_index: Vec<_> = actual
                    .chunks()
                    .iter()
                    .map(|(t, c)| (*t, spans(c)))
                    .collect();
                let mut expected_index: Vec<_> = expected
                    .chunks()
                    .iter()
                    .map(|(t, c)| (*t, spans(c)))
                    .collect();
                actual_index.sort();
                expected_index.sort();
                assert_eq!(actual_index, expected_index, "{context}");
                for (tag, chunks) in actual.chunks() {
                    let chunk_type = ChunkType::from(tag);
                    if matches!(chunk_type, ChunkType::STR | ChunkType::STRx) {
                        assert_eq!(chunks[0].kept_sparsely(), sparse, "{context}");
                        if sparse {
                            assert_eq!(actual.chunk_data(chunk_type), None, "{context}");
                            continue;
                        }
                    }
                    assert!(
                        actual.chunk_data(chunk_type) == expected.chunk_data(chunk_type),
                        "{context}: {tag:?}"
                    );
                }
                assert_same_strings(&actual, expected, &context);
            }
        }

        /// A strings chunk just over the threshold with a table that has a bit of everything:
        /// strings starting and ending in the table, one starting in the table and running past
        /// it, overlapping and repeated strings, one pointing at a terminator, an unterminated
        /// one at the end, and offsets at and past the declared length. Returns the declared
        /// length, the data, and where its table ends.
        fn kitchen_sink(dim: usize) -> (usize, Vec<u8>, usize) {
            let declared = THRESHOLD + 64;
            let table_end = 12 * dim;
            let body = table_end + 100;
            let max = if dim == 2 { 0xFFFF } else { u32::MAX };
            let far = |extended: usize, legacy: u32| {
                if dim == 4 { extended as u32 } else { legacy }
            };
            let offsets = [
                // The second offset's own table entry: a string that ends in the table
                dim as u32,
                // The last table entry, which has no NUL: runs past the table into "tail"
                (11 * dim) as u32,
                body as u32,
                (body + 2) as u32,
                body as u32,
                // The NUL after "abcdef"
                (body + 6) as u32,
                (body + 5000) as u32,
                // Unterminated, to the end of the chunk (for STR, as far as a u16 reaches)
                far(declared - 50, 60_000),
                far(declared - 1, 65_000),
                far(declared, 0),
                // Past the declared length for STRx, the last u16 for STR
                max,
            ];
            let data = strings_data(
                dim,
                declared,
                11,
                &offsets,
                (b'.', 0),
                &[
                    (table_end, b"tail\0"),
                    (body, b"abcdef\0"),
                    (body + 5000, b"hello\0"),
                    (60_000, b"mid\0"),
                    (70_000, b"\0"),
                ],
            );
            (declared, data, table_end)
        }

        #[test]
        fn strings_chunks_over_the_threshold_are_kept_sparsely() {
            for dim in [2, 4] {
                let (declared, data, _) = kitchen_sink(dim);
                let chk = chk_with_strings(dim, declared, &data, declared);
                assert_matches_reference(&chk, &[7, 4096, chk.len()], true, &format!("{dim}"));

                // Only the table and strings are kept: all of it is well under a KB, except the
                // unterminated STR string at 65,535 (to the NUL at 70,000) and the STR strings at
                // 60,000 and 65,000 that run into it
                let Parsed { store, .. } =
                    assert_ok!(stream(&chk, &ResourceLimits::default(), 4096));
                let kept = store.len() - 8;
                if dim == 4 {
                    assert!(kept < 300, "{kept}");
                } else {
                    assert!(kept < 10_400, "{kept}");
                }
            }
        }

        #[test]
        fn sparse_strings_chunks_cut_short() {
            for dim in [2, 4] {
                let (declared, data, table_end) = kitchen_sink(dim);
                let body = table_end + 100;
                let cuts = [
                    ("inside the table", 5 * dim + 1),
                    ("at the end of the table", table_end),
                    ("inside a string", body + 3),
                    ("between strings", body + 2000),
                ];
                for (what, present) in cuts {
                    let chk = chk_with_strings(dim, declared, &data, present);
                    let context = format!("{dim}, {what}");
                    assert_matches_reference(&chk, &[1, 5, chk.len()], true, &context);
                }
                // Too short to be indexed at all
                let chk = chk_with_strings(dim, declared, &data, dim - 1);
                assert_matches_reference(&chk, &[1], true, &format!("{dim}, too short"));
            }
        }

        #[test]
        fn sparse_strings_chunks_with_few_or_too_many_strings() {
            let declared = THRESHOLD + 64;
            let nul_every_50 = (b'a', 50);
            for dim in [2, 4] {
                for count in [0, 1] {
                    let data = strings_data(dim, declared, count, &[7, 8], nul_every_50, &[]);
                    let chk = chk_with_strings(dim, declared, &data, declared);
                    let context = format!("{dim}, count {count}");
                    assert_matches_reference(&chk, &[4096], true, &context);
                    let Parsed { store, .. } =
                        assert_ok!(stream(&chk, &ResourceLimits::default(), 4096));
                    // Just the count
                    assert_eq!(store.len() - 8, dim, "{context}");
                }
            }

            // More strings than the chunk has room for offsets: the table is as long as the
            // chunk allows (for STR, a u16 count can't get there)
            let mut seed = 1u64;
            let offsets: Vec<u32> = (0..declared / 4 - 1)
                .map(|_| (next(&mut seed) % (declared as u64 + 4096)) as u32)
                .collect();
            let data = strings_data(4, declared, u32::MAX, &offsets, nul_every_50, &[]);
            for present in [40_000, declared] {
                let chk = chk_with_strings(4, declared, &data, present);
                let context = format!("count u32::MAX, {present} bytes");
                assert_matches_reference(&chk, &[65_536], true, &context);
            }
        }

        #[test]
        fn only_strings_chunks_over_the_threshold_are_kept_sparsely() {
            for dim in [2, 4] {
                for declared in [THRESHOLD, THRESHOLD + 1] {
                    let data = strings_data(
                        dim,
                        declared,
                        3,
                        &[100, 2000],
                        (b'.', 0),
                        &[(100, b"one\0"), (2000, b"two\0")],
                    );
                    let chk = chk_with_strings(dim, declared, &data, declared);
                    let sparse = declared > THRESHOLD;
                    let context = format!("{dim}, {declared}");
                    assert_matches_reference(&chk, &[4096], sparse, &context);
                    let Parsed { store, .. } =
                        assert_ok!(stream(&chk, &ResourceLimits::default(), 4096));
                    let expected = if sparse { 3 * dim + 8 } else { declared };
                    assert_eq!(store.len() - 8, expected, "{context}");
                }
            }
        }

        /// xorshift64*
        fn next(state: &mut u64) -> u64 {
            *state ^= *state >> 12;
            *state ^= *state << 25;
            *state ^= *state >> 27;
            state.wrapping_mul(0x2545_F491_4F6C_DD1D)
        }

        #[test]
        fn random_sparse_strings_chunks_match_the_reference() {
            let mut seed = 0x5EED_0F57_u64;
            let mut rng = |bound: usize| (next(&mut seed) % bound.max(1) as u64) as usize;
            for case in 0..300 {
                let dim = if rng(2) == 0 { 2 } else { 4 };
                let declared = THRESHOLD + 1 + rng(8192);
                let full = rng(4) == 0;
                let max_count = if dim == 2 { 0xFFFF } else { u32::MAX as usize };
                let count = match rng(10) {
                    0 => 0,
                    1 => 1,
                    // Huge tables only when cut short, to keep the number of ids down
                    2 if !full => max_count,
                    3..=6 => 2 + rng(64),
                    _ => 2 + rng(2000),
                };
                let table_end = dim * count.min((declared - dim) / dim).max(1);
                let entries = count.saturating_sub(1).min(table_end / dim - 1);
                let max_value = if dim == 2 { 0x10000 } else { declared + 100 };
                let offsets: Vec<u32> = (0..entries)
                    .map(|_| {
                        let value = match rng(20) {
                            0..=11 => table_end + rng(30_000),
                            12..=14 => rng(table_end),
                            15..=16 => declared.saturating_sub(rng(200)),
                            17 => declared + rng(100),
                            _ => rng(declared),
                        };
                        // (Wrapped rather than clamped, so a u16 table doesn't point thousands of
                        // ids at its last offset)
                        (value % max_value) as u32
                    })
                    .collect();
                // Every id's lookup scans its string, so only a few may point into long regions
                // without a NUL
                let nul_every = if entries > 64 {
                    [3, 40, 1000][rng(3)]
                } else {
                    [0, 3, 40, 1000, 100_000][rng(5)]
                };
                let filler_byte = [b'.', 0x80, 0xB0, 0xEA][rng(4)];
                let filler = (filler_byte, nul_every);
                // A chunk cut short only needs building as far as it goes
                let len = if full {
                    declared
                } else {
                    // Huge tables mean as many ids as the chunk has room for, each looked up
                    // several times over
                    let cap = if count == max_count { 30_000 } else { 100_000 };
                    (table_end + 40_000).min(declared).min(cap)
                };
                let nuls: Vec<(usize, &[u8])> = (0..rng(20))
                    .map(|_| {
                        let at = (table_end + rng(40_000)).min(len - 1);
                        (at, &b"\0"[..])
                    })
                    .collect();
                let data = strings_data(dim, len, count as u32, &offsets, filler, &nuls);
                let present = if full { declared } else { rng(len + 1) };
                let chk = chk_with_strings(dim, declared, &data, present);
                let piece_size = if full {
                    512 + rng(65_536)
                } else {
                    [1 + rng(16), 17 + rng(5000), chk.len()][rng(3)]
                };
                let context = format!("case {case}");
                assert_matches_reference(&chk, &[piece_size], true, &context);
            }
        }

        #[test]
        fn repeated_strings_chunks_with_one_kept_sparsely_need_random_access() {
            let large = |dim: usize| {
                let data = strings_data(
                    dim,
                    THRESHOLD + 10,
                    2,
                    &[50],
                    (b'.', 0),
                    &[(50, b"large\0")],
                );
                chunk(tag(dim), &data)
            };
            let small = |dim: usize| {
                chunk(
                    tag(dim),
                    &strings_data(dim, 20, 2, &[8], (0, 0), &[(8, b"small\0")]),
                )
            };
            for dim in [2, 4] {
                for (what, rest) in [
                    ("small then large", [small(dim), large(dim)].concat()),
                    ("large then small", [large(dim), small(dim)].concat()),
                    ("large then large", [large(dim), large(dim)].concat()),
                ] {
                    let data = [chk_without_strings(), rest].concat();
                    for piece_size in [1, 4096, data.len()] {
                        let result = stream(&data, &ResourceLimits::default(), piece_size);
                        assert!(
                            matches!(result, Err(ChkError::NeedsRandomAccess)),
                            "{dim}, {what}, {piece_size}: {result:?}"
                        );
                    }
                    let expected = outcome(Chk::from_whole_buffer_with_limits(
                        data.clone(),
                        None,
                        &whole_buffer_limits(),
                    ));
                    assert!(expected.is_ok());
                    let actual = outcome(Chk::from_bytes(data, None));
                    assert_same_outcome(&actual, &expected, &format!("{dim}, {what}"));
                }
            }

            // Chunks of different types don't merge, and one too short to be indexed doesn't count
            for rest in [
                [large(2), large(4)].concat(),
                [header(b"STR ", 1), vec![7], large(2)].concat(),
            ] {
                let data = [chk_without_strings(), rest].concat();
                assert_matches_reference(&data, &[4096], true, "no merge");
            }
        }

        #[test]
        fn many_ids_into_one_long_unterminated_region_stay_fast() {
            // 200,000 ids pointing into a 1 MiB region with no NUL, which is all kept. Every
            // string runs to the end of the chunk.
            let count = 200_001;
            let table_end = 4 * count;
            let region = 1 << 20;
            let declared = table_end + region;
            let offsets: Vec<u32> = (1..count)
                .map(|i| {
                    if i % 2 == 0 {
                        // Short strings, for encoding detection to get through quickly
                        declared - 1 - i % 64
                    } else {
                        table_end + (i * 5) % region
                    }
                })
                .map(|offset| offset as u32)
                .collect();
            let data = strings_data(4, declared, count as u32, &offsets, (0xB0, 0), &[]);
            let chk = chk_with_strings(4, declared, &data, declared);
            let reference = assert_ok!(Chk::from_whole_buffer_with_limits(
                chk.clone(),
                None,
                &whole_buffer_limits()
            ));
            let actual = assert_ok!(stream_chk(&chk, &ResourceLimits::default(), 1 << 16));
            assert!(actual.chunks()[b"STRx"][0].kept_sparsely());
            let (a, e) = (&actual.raw_strings, &reference.raw_strings);

            // The strings are megabytes in total, so they're compared by where they start and end
            let ids = (0..count).map(StringId);
            let spans = |raw: &RawStringsChunk, strings: Vec<&[u8]>| -> Vec<(isize, usize)> {
                let start = raw.get_raw_bytes(StringId(1)).unwrap().as_ptr() as isize;
                strings
                    .iter()
                    .map(|s| (s.as_ptr() as isize - start, s.len()))
                    .collect()
            };
            let actual_spans = spans(a, a.raw_bytes_for_ids(ids.clone()));
            assert_eq!(actual_spans.len(), count - 1);
            assert!(actual_spans == spans(e, e.raw_bytes_for_ids(ids)));

            let even_ids: HashSet<_> = (2..count).step_by(2).map(StringId).collect();
            let actual = StringsChunk::with_auto_encoding(Arc::clone(a), even_ids.clone());
            let expected = StringsChunk::with_auto_encoding(Arc::clone(e), even_ids);
            assert_eq!(actual.encoding, expected.encoding);
        }

        #[test]
        fn retained_bytes_limit_applies_as_the_table_and_strings_are_kept() {
            let declared = THRESHOLD + 64;
            let data = strings_data(
                4,
                declared,
                1000,
                &[5000, 6000],
                (b'.', 0),
                &[(5000, &[b'x'; 100]), (5100, b"\0")],
            );
            let chk = chk_with_strings(4, declared, &data, declared);
            let Parsed { store, .. } = assert_ok!(stream(&chk, &ResourceLimits::trusted(), 4096));
            // `VER `, `DIM ` and `ERA `, the 4,000 byte table, 101 bytes of string, and the
            // unterminated string at 6,000 to the end of the chunk
            let kept = store.len();
            assert_eq!(kept, 8 + 4000 + 101 + (declared - 6000));

            // Short of the table, short of the strings, and exactly enough
            for (limit, fits) in [(8 + 2000, false), (8 + 4050, false), (kept, true)] {
                let limits = ResourceLimits {
                    max_chk_retained_bytes: limit,
                    ..ResourceLimits::default()
                };
                let mut parser = ChkParser::new(None, &limits);
                let fed = chk.chunks(4096).try_for_each(|piece| parser.feed(piece));
                if fits {
                    assert_ok!(fed);
                    assert_ok!(parser.finish());
                } else {
                    // It fails while being fed, not once the chunk ends
                    let error = fed.unwrap_err();
                    assert!(
                        matches!(
                            error,
                            ChkError::ResourceLimit(ResourceLimitError::Exceeded {
                                resource: Resource::ChkRetainedBytes,
                                limit: l,
                                ..
                            }) if l == limit
                        ),
                        "{limit}: {error:?}"
                    );
                }
            }
        }
    }
}
