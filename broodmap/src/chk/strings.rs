use std::borrow::Cow;
use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;
use thiserror::Error;

#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash, Ord, PartialOrd)]
pub struct StringId(pub usize);

impl From<u16> for StringId {
    fn from(value: u16) -> Self {
        Self(value as usize)
    }
}

impl From<u32> for StringId {
    fn from(value: u32) -> Self {
        Self(value as usize)
    }
}

/// A CHK structure that contains string IDs that need to be decoded from the strings chunk. This
/// allows you to specify a general way to decode the whole struct.
pub trait ChkDecode<T> {
    /// Decodes this CHK structure into a `T` using the strings from `strings_chunk`.
    fn decode_strings(&self, strings_chunk: &StringsChunk) -> T;
}

/// A type that can return an iterator over all the CHK string IDs it references.
pub trait UsedChkStrings {
    /// Returns an iterator over all the string IDs that this CHK structure references.
    fn used_string_ids(&self) -> Box<dyn Iterator<Item = StringId> + '_>;
}

impl<T, E> UsedChkStrings for &Result<T, E>
where
    T: UsedChkStrings,
{
    fn used_string_ids(&self) -> Box<dyn Iterator<Item = StringId> + '_> {
        match self {
            Ok(v) => v.used_string_ids(),
            Err(_) => Box::new(std::iter::empty()),
        }
    }
}

#[derive(Error, Debug, Copy, Clone, Eq, PartialEq)]
pub enum StringsChunkError {
    #[error("No strings chunk found")]
    NoStringsChunk,
    #[error("Strings data too short")]
    DataTooShort,
}

#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum StringsChunkKind {
    Legacy,
    Extended,
}

/// The bytes backing a [`StringsChunkData`].
#[derive(Debug, Clone)]
enum StringsBytes {
    Owned(Vec<u8>),
    /// A range of a CHK's bytes, shared with the [`crate::Chk`] it was read from. The strings
    /// chunk is often most of a CHK (EUD maps keep their payload in it, which can be over
    /// 100 MB), so copying it out would hold all of that in memory twice.
    Shared {
        chk: Arc<Vec<u8>>,
        range: Range<usize>,
    },
    /// The parts of a large strings chunk that its string table can reach, shared with the
    /// [`crate::Chk`] they were kept for (see [`crate::ChkParser`]). The rest of the chunk was
    /// never kept: in an EUD map that's the 100+ MB payload that follows a few KB of strings.
    Sparse(SparseBytes),
}

/// What was kept of a strings chunk kept sparsely.
#[derive(Debug, Clone)]
struct SparseBytes {
    store: Arc<Vec<u8>>,
    /// Where the kept bytes are in `store`: every run, one after another.
    kept: Range<usize>,
    /// The length of the chunk's data, including what wasn't kept.
    len: usize,
    runs: Vec<KeptRun>,
}

/// A stretch of a sparsely kept strings chunk's data that was kept. It starts `start` bytes into
/// the chunk's data and `kept_offset` bytes into what was kept of it, and runs until the next
/// run's `kept_offset` (or the end of what was kept). Runs are in chunk order, and never adjoin:
/// bytes that are contiguous in the chunk are one run, so a string the run holds the start of
/// is in it up to its terminator.
///
/// `u32` is enough, and keeps a hostile string table's runs small: a chunk's declared length is
/// at most `i32::MAX`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct KeptRun {
    pub(crate) start: u32,
    pub(crate) kept_offset: u32,
}

impl SparseBytes {
    /// The run holding `offset`, as where it starts in the chunk and its bytes.
    fn run_at(&self, offset: usize) -> Option<(usize, &[u8])> {
        let index = self
            .runs
            .partition_point(|run| run.start as usize <= offset)
            .checked_sub(1)?;
        let run = self.runs.get(index)?;
        let kept_len = self.kept.len();
        let end = self
            .runs
            .get(index + 1)
            .map_or(kept_len, |next| next.kept_offset as usize);
        let begin = self.kept.start.checked_add(run.kept_offset as usize)?;
        let end = self.kept.start.checked_add(end.min(kept_len))?;
        let bytes = self.store.get(begin..end)?;
        let start = run.start as usize;
        (offset - start < bytes.len()).then_some((start, bytes))
    }
}

#[derive(Debug, Clone)]
pub struct StringsChunkData {
    pub kind: StringsChunkKind,
    data: StringsBytes,
}

impl StringsChunkData {
    pub fn legacy(data: Vec<u8>) -> Self {
        Self {
            kind: StringsChunkKind::Legacy,
            data: StringsBytes::Owned(data),
        }
    }

    pub fn extended(data: Vec<u8>) -> Self {
        Self {
            kind: StringsChunkKind::Extended,
            data: StringsBytes::Owned(data),
        }
    }

    /// Uses `range` of `chk` as the string data without copying it. Panics if `range` is out of
    /// bounds.
    pub(crate) fn shared(kind: StringsChunkKind, chk: Arc<Vec<u8>>, range: Range<usize>) -> Self {
        assert!(range.start <= range.end && range.end <= chk.len());
        Self {
            kind,
            data: StringsBytes::Shared { chk, range },
        }
    }

    /// Uses the parts of a strings chunk `len` bytes long that were kept, `runs` of it stored one
    /// after another in `kept` of `store`, as the string data without copying them. Panics if
    /// `kept` is out of bounds; runs that don't fit in it are treated as not kept.
    pub(crate) fn sparse(
        kind: StringsChunkKind,
        store: Arc<Vec<u8>>,
        kept: Range<usize>,
        len: usize,
        runs: Vec<KeptRun>,
    ) -> Self {
        assert!(kept.start <= kept.end && kept.end <= store.len());
        Self {
            kind,
            data: StringsBytes::Sparse(SparseBytes {
                store,
                kept,
                len,
                runs,
            }),
        }
    }

    /// The contiguous run of data that holds `offset`, as where it starts in the chunk's data and
    /// its bytes, or [None] if `offset` is out of bounds or wasn't kept.
    fn run_at(&self, offset: usize) -> Option<(usize, &[u8])> {
        let bytes = match &self.data {
            StringsBytes::Owned(data) => data.as_slice(),
            StringsBytes::Shared { chk, range } => chk.get(range.clone())?,
            StringsBytes::Sparse(sparse) => return sparse.run_at(offset),
        };
        (offset < bytes.len()).then_some((0, bytes))
    }

    /// Returns the size of a dimension (an offset or the string count) in this strings chunk.
    pub fn dim_size(&self) -> usize {
        match self.kind {
            StringsChunkKind::Legacy => 2,
            StringsChunkKind::Extended => 4,
        }
    }

    /// Returns the length of the total data section in bytes. For a chunk kept sparsely, this is
    /// the length of the whole chunk, not just the parts that were kept.
    pub fn bytes_len(&self) -> usize {
        match &self.data {
            StringsBytes::Owned(data) => data.len(),
            StringsBytes::Shared { range, .. } => range.len(),
            StringsBytes::Sparse(sparse) => sparse.len,
        }
    }

    /// Returns the bytes of the string at `offset`: everything up to a null byte or the end of the
    /// data. [None] if `offset` is out of bounds, or (for a chunk kept sparsely) isn't the start
    /// of a string its table points to. The encoding of this string is not guaranteed, and it
    /// should be decoded before use.
    pub(crate) fn read_str_bytes(&self, offset: usize) -> Option<&[u8]> {
        let (start, run) = self.run_at(offset)?;
        let data = run.get(offset - start..)?;
        Some(data.split(|b| *b == 0).next().unwrap_or(data))
    }

    /// Returns a dimension-sized value at the specified index, or [None] if the index exceeds the
    /// bounds of the data. Note that this will only check the bounds relative to the entire data
    /// section, so indexes that exceed the chunk's stated maximum length but still reside in the
    /// string data will return a value.
    pub(crate) fn get_dim(&self, index: usize) -> Option<usize> {
        let dim_size = self.dim_size();
        let offset = index.checked_mul(dim_size)?;
        let (start, run) = self.run_at(offset)?;
        let offset = offset - start;
        let bytes = run.get(offset..offset.checked_add(dim_size)?)?;
        match self.kind {
            StringsChunkKind::Legacy => Some(u16::from_le_bytes(bytes.try_into().ok()?) as usize),
            StringsChunkKind::Extended => Some(u32::from_le_bytes(bytes.try_into().ok()?) as usize),
        }
    }
}

#[derive(Debug, Clone)]
pub struct RawStringsChunk {
    /// The string data any reads will be done from.
    pub data: StringsChunkData,
    /// The maximum number of strings this chunk contains. This is the value its header claims it
    /// contains (but due to map protection techniques, the actual number may be less).
    pub max_len: usize,
}

impl RawStringsChunk {
    pub fn from_bytes(
        legacy_bytes: Option<Cow<'_, [u8]>>,
        extended_bytes: Option<Cow<'_, [u8]>>,
    ) -> Result<RawStringsChunk, StringsChunkError> {
        let data = match (legacy_bytes, extended_bytes) {
            (_, Some(extended_bytes)) => StringsChunkData::extended(extended_bytes.into_owned()),
            (Some(legacy_bytes), None) => StringsChunkData::legacy(legacy_bytes.into_owned()),
            (None, None) => return Err(StringsChunkError::NoStringsChunk),
        };
        Self::from_data(data)
    }

    pub(crate) fn from_data(data: StringsChunkData) -> Result<RawStringsChunk, StringsChunkError> {
        let dim_size = data.dim_size();
        let max_len = data
            .get_dim(0)
            .ok_or(StringsChunkError::DataTooShort)?
            .min(data.bytes_len().saturating_sub(dim_size) / dim_size);

        Ok(RawStringsChunk { data, max_len })
    }

    /// The offset of the string at index `index`, if it's in bounds.
    fn string_offset(&self, index: StringId) -> Option<usize> {
        let index = index.0;
        if index == 0 || index >= self.max_len {
            return None;
        }
        self.data
            .get_dim(index)
            .filter(|&offset| offset < self.data.bytes_len())
    }

    /// Returns the bytes that make up the string at index `index`, or [None] if the index is out of
    /// bounds. The encoding of this string is not guaranteed, and it should be decoded before use.
    pub fn get_raw_bytes(&self, index: StringId) -> Option<&[u8]> {
        self.data.read_str_bytes(self.string_offset(index)?)
    }

    /// Returns the raw bytes for a set of string IDs while scanning the backing string data at
    /// most once. This matters for encoding detection: protected input can point many different
    /// IDs into the same long unterminated byte range, which would otherwise cause quadratic
    /// repeated terminator searches.
    pub(crate) fn raw_bytes_for_ids(
        &self,
        string_ids: impl IntoIterator<Item = StringId>,
    ) -> Vec<&[u8]> {
        let mut offsets = string_ids
            .into_iter()
            .filter_map(|id| self.string_offset(id))
            .collect::<Vec<_>>();
        offsets.sort_unstable_by(|a, b| b.cmp(a));

        let mut result = Vec::with_capacity(offsets.len());
        let mut offsets = offsets.into_iter().peekable();
        // The data is scanned one contiguous run at a time (a chunk that wasn't kept sparsely is
        // one run), taking the strings that start in it, furthest first. Every string ends in the
        // run it starts in, since a run of a sparse chunk holds each string it has the start of
        // up to its terminator.
        while let Some(&furthest) = offsets.peek() {
            let Some((run_start, run)) = self.data.run_at(furthest) else {
                // Not reachable: every in-bounds offset of a sparse chunk's table was kept
                offsets.next();
                continue;
            };
            // Start at the end of the furthest string instead of the end of the run. Every other
            // string in the run starts before that one, and what follows the strings can be far
            // larger than they are: an EUD map's `STRx` chunk is a few KB of strings and 100+ MB
            // of payload (though that much is only ever in a run if it was read whole).
            let furthest = furthest - run_start;
            let furthest_end = run[furthest..]
                .iter()
                .position(|b| *b == 0)
                .map_or(run.len(), |len| furthest + len);
            let mut scan_pos = furthest_end;
            let mut next_terminator = furthest_end;
            // Offsets are in descending order and the furthest is in this run, so the ones from
            // its start on are all in it
            while let Some(offset) = offsets.next_if(|&offset| offset >= run_start) {
                let offset = offset - run_start;
                while scan_pos > offset {
                    scan_pos -= 1;
                    if run[scan_pos] == 0 {
                        next_terminator = scan_pos;
                    }
                }
                result.push(&run[offset..next_terminator]);
            }
        }
        result
    }
}

/// Legacy string encoding methods used before SC:R. This can be used in a [StringEncoding] either
/// to always decode via the legacy encoding, or to fall back to the legacy encoding if the string
/// is not valid UTF-8.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum LegacyCodePage {
    /// Strings will be decoded using CP-1252 (lossy).
    Latin,
    // Strings will be decoded using CP-949 (lossy).
    Korean,
}

/// Specifies how strings in the CHK file should be decoded.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum StringEncoding {
    /// All strings will be decoded using UTF-8 (lossy).
    Utf8,
    /// All strings will be decoded using UTF-8, falling back to the specified encoding if the
    /// string is not valid UTF-8 (e.g. if it is actually CP-949). The fallback conversion will be
    /// done in a lossy fashion.
    Utf8WithFallback(LegacyCodePage),
    /// All strings will be decoded using the specified legacy encoding (lossy).
    Legacy(LegacyCodePage),
}

#[derive(Debug, Clone)]
pub struct StringsChunk {
    pub encoding: StringEncoding,
    pub inner: Arc<RawStringsChunk>,
}

impl StringsChunk {
    pub fn with_known_encoding(
        strings_chunk: Arc<RawStringsChunk>,
        encoding: StringEncoding,
    ) -> StringsChunk {
        StringsChunk {
            encoding,
            inner: strings_chunk,
        }
    }

    pub fn with_auto_encoding(
        strings_chunk: Arc<RawStringsChunk>,
        used_string_ids: HashSet<StringId>,
    ) -> StringsChunk {
        // SC 1.16.1 used either CP-949 or CP-1252 encoding for all map strings depending on whether
        // the system locale was set to Korea or not. SC:R considers each string separately,
        // defaulting to UTF-8(*), and if the string cannot be decoded with UTF-8, SC:R guesses
        // between CP-949 and CP-1252 based on the string contents.
        //
        // (*) Unit names(?) seem to have special handling to use 949 unless the 949-vs-1252 guess
        // prefers 1252, in which case UTF-8 used if possible before falling back to 1252. This
        // doesn't make much sense but that's how it appears to go.
        //
        // This library tries to do a bit better than SC:R does, as maps with full 1252/949
        // encoding may have a few short strings that weren't intended to be UTF-8 but could be
        // decoded using it. At the same time, we want to try to be compatible with maps that in do
        // mix UTF-8 and legacy encoding -- they do exist, so when we detect the map to be using
        // UTF-8, we will also try to pick a fallback to one of the legacy codepages like SC:R does.
        //
        // There have been maps in the wild that mix 949/1252 encodings due to being edited over
        // years(?) by different creators. Currently, we don't try to support such cases.
        let mut weight_korean = 0;
        let mut weight_other = 0;
        let mut weight_utf8 = 0;
        for bytes in strings_chunk.raw_bytes_for_ids(used_string_ids) {
            let mut non_ascii_seen = [false; 128];
            for &byte in bytes.iter().filter(|&&byte| byte >= 0x80) {
                non_ascii_seen[(byte - 0x80) as usize] = true;
            }
            let non_ascii_1252 = non_ascii_seen.into_iter().filter(|seen| *seen).count();

            let is_valid_utf8 = std::str::from_utf8(bytes).is_ok();

            let (korean, _, korean_had_errors) = encoding_rs::EUC_KR.decode(bytes);
            let mut hangul_chars = 0;
            let mut possible_non_ascii = 0;
            if korean_had_errors {
                // This was not valid 949 encoding. Sometimes there may be maps that have been
                // edited in both encodings, so just take this as a heavy hint towards 1252
                if !is_valid_utf8 {
                    weight_other += 5
                }
            } else {
                (hangul_chars, possible_non_ascii) =
                    korean
                        .chars()
                        .fold((0, 0), |(hangul_chars, possible_non_ascii), c| {
                            if matches!(c, '\u{ac00}'..='\u{d7af}' | '\u{3130}'..='\u{318f}') {
                                (hangul_chars + 1, possible_non_ascii)
                            } else if c as u32 >= 0x80 {
                                (hangul_chars, possible_non_ascii + 1)
                            } else {
                                (hangul_chars, possible_non_ascii)
                            }
                        });
            }

            // Since some 1252 characters can appear as hangul, if there is only a single
            // non-ascii character used, assume it is 1252
            let had_hangul = hangul_chars >= 1 && non_ascii_1252 >= 2;
            if is_valid_utf8 && non_ascii_1252 > 10 {
                // This map definitely should be counted as having UTF-8 strings
                weight_utf8 += 50
            } else if had_hangul && (hangul_chars >= 5 || hangul_chars > possible_non_ascii) {
                weight_korean += 1
            } else if non_ascii_1252 > 0 {
                if is_valid_utf8 {
                    weight_utf8 += 1
                } else {
                    weight_other += 1
                }
            }
        }

        let fallback = if weight_korean == 0 && weight_other == 0 {
            None
        } else if weight_korean >= weight_other {
            Some(LegacyCodePage::Korean)
        } else {
            Some(LegacyCodePage::Latin)
        };
        let use_utf8 = match fallback {
            Some(LegacyCodePage::Korean) => {
                weight_utf8 > 5 || (weight_utf8 > 0 && weight_korean < 20)
            }
            Some(LegacyCodePage::Latin) => {
                weight_utf8 > 10 || (weight_utf8 > 0 && weight_other < 20)
            }
            None => true,
        };

        let encoding = if use_utf8 {
            if let Some(fallback) = fallback {
                StringEncoding::Utf8WithFallback(fallback)
            } else {
                StringEncoding::Utf8
            }
        } else {
            assert!(fallback.is_some());
            StringEncoding::Legacy(fallback.unwrap())
        };

        Self::with_known_encoding(strings_chunk, encoding)
    }

    fn decode_bytes(
        bytes: &[u8],
        encoding: StringEncoding,
    ) -> Option<(Cow<'_, str>, StringEncoding)> {
        match encoding {
            StringEncoding::Utf8 => Some((String::from_utf8_lossy(bytes), encoding)),
            StringEncoding::Utf8WithFallback(fallback) => std::str::from_utf8(bytes)
                .map(|s| Some((s.into(), encoding)))
                .unwrap_or_else(|_| Self::decode_bytes(bytes, StringEncoding::Legacy(fallback))),
            StringEncoding::Legacy(LegacyCodePage::Latin) => {
                let (result, _, _) = encoding_rs::WINDOWS_1252.decode(bytes);
                Some((result, encoding))
            }
            StringEncoding::Legacy(LegacyCodePage::Korean) => {
                let (result, _, _) = encoding_rs::EUC_KR.decode(bytes);
                Some((result, encoding))
            }
        }
    }

    pub fn get(&self, index: StringId) -> Option<Cow<'_, str>> {
        self.inner
            .get_raw_bytes(index)
            .and_then(|bytes| Self::decode_bytes(bytes, self.encoding).map(|(s, _)| s))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn empty_string_chunks_return_an_error_instead_of_panicking() {
        assert!(matches!(
            RawStringsChunk::from_bytes(Some(Cow::Borrowed(&[])), None),
            Err(StringsChunkError::DataTooShort)
        ));
        assert!(matches!(
            RawStringsChunk::from_bytes(None, Some(Cow::Borrowed(&[]))),
            Err(StringsChunkError::DataTooShort)
        ));
    }

    #[test]
    fn batched_raw_string_reads_match_terminator_semantics() {
        let mut data = vec![0; 18];
        data[2..4].copy_from_slice(&10u16.to_le_bytes());
        data[4..6].copy_from_slice(&11u16.to_le_bytes());
        data[6..8].copy_from_slice(&15u16.to_le_bytes());
        data[8..10].copy_from_slice(&99u16.to_le_bytes());
        data[10..18].copy_from_slice(b"abc\0?xyz");
        let strings = RawStringsChunk {
            data: StringsChunkData::legacy(data),
            max_len: 5,
        };

        let result =
            strings.raw_bytes_for_ids([StringId(1), StringId(2), StringId(3), StringId(4)]);
        assert_eq!(
            result,
            [b"xyz".as_slice(), b"bc".as_slice(), b"abc".as_slice()]
        );
    }

    #[test]
    fn batched_raw_string_reads_stop_at_the_end_of_the_furthest_string() {
        let mut data = vec![0; 6];
        data[2..4].copy_from_slice(&6u16.to_le_bytes());
        data[4..6].copy_from_slice(&9u16.to_le_bytes());
        data.extend_from_slice(b"ab\0cd\0payload\0that no string points into");
        let strings = RawStringsChunk {
            data: StringsChunkData::legacy(data),
            max_len: 3,
        };

        let result = strings.raw_bytes_for_ids([StringId(1), StringId(2)]);
        assert_eq!(result, [b"cd".as_slice(), b"ab".as_slice()]);
        assert!(strings.raw_bytes_for_ids([]).is_empty());
    }
}
