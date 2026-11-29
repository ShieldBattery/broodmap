use std::fmt::{Display, Formatter};

use thiserror::Error;

const MIB: usize = 1024 * 1024;

/// Resource ceilings applied while parsing and extracting map data.
///
/// The defaults are intentionally finite and suitable for untrusted input. Callers loading data
/// from a trusted source may opt in to the format's historical permissiveness with
/// [`ResourceLimits::trusted`]. Network services must also limit request bodies before collecting
/// them into the byte slice passed to this crate.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct ResourceLimits {
    /// Maximum size of an MPQ archive passed to [`crate::Mpq::from_bytes`].
    pub max_map_bytes: usize,
    /// Maximum number of entries materialized for either MPQ metadata table.
    pub max_mpq_table_entries: usize,
    /// Maximum declared and extracted size of one file read whole out of an MPQ archive.
    ///
    /// The CHK that [`crate::extract_chk_from_map_with_limits`] streams out of a map is bounded by
    /// `max_chk_bytes` instead (and by `max_chk_retained_bytes` too, when it has to be read whole).
    pub max_mpq_file_bytes: usize,
    /// Maximum expansion ratio of an MPQ sector (default: 500).
    ///
    /// Each decompression stage, including intermediate stages and compatibility zero-padding,
    /// may produce at most `max(4096, compressed_sector_bytes * ratio)` bytes. The input size is
    /// the original sector's actual bytes, including its compression mask, not an intermediate
    /// stage's size or the archive's advertised length. The 4 KiB allowance preserves ordinary
    /// small sectors. Absolute file/output limits still apply. Use `usize::MAX` to disable this
    /// ratio limit; zero permits only the 4 KiB allowance.
    pub max_mpq_compression_ratio: usize,
    /// Maximum number of sectors used to represent one MPQ file.
    pub max_mpq_file_sectors: usize,
    /// Maximum amount of CHK data processed: the bytes streamed through a [`crate::ChkParser`]
    /// or passed to [`crate::Chk::from_bytes_with_limits`].
    ///
    /// This bounds work, not memory: a parsed CHK only keeps the chunks it uses, which
    /// `max_chk_retained_bytes` bounds.
    pub max_chk_bytes: usize,
    /// Maximum number of chunk data bytes a parsed [`crate::Chk`] keeps in memory.
    ///
    /// A CHK parsed as a stream keeps only the data of the chunks it indexes, and of a strings
    /// chunk over 1 MiB only its string table and strings. A CHK that can't be parsed as a stream
    /// (backward jump chunks, or repeated strings chunks where one is over 1 MiB) is read and kept
    /// whole, and all of it counts against this.
    pub max_chk_retained_bytes: usize,
    /// Maximum number of CHK headers visited, including jump chunks.
    pub max_chk_chunks: usize,
    /// Maximum retained chunks sharing one tag.
    pub max_chk_chunks_per_tag: usize,
    /// Maximum number of bytes produced by merging chunks with the same tag.
    ///
    /// This only applies where a merge allocates: several chunks of a type whose chunks append to
    /// or partially overwrite each other. A tag's only chunk, or the last one of a type where
    /// later chunks replace earlier ones, is read in place and bounded by `max_chk_retained_bytes`
    /// alone.
    pub max_merged_chunk_bytes: usize,
}

impl ResourceLimits {
    pub(crate) fn mpq_sector_expansion_limit(&self, compressed_bytes: usize) -> usize {
        if self.max_mpq_compression_ratio == usize::MAX {
            return usize::MAX;
        }
        compressed_bytes
            .saturating_mul(self.max_mpq_compression_ratio)
            .max(4096)
    }

    /// Limits for trusted local inputs, preserving the parser's previous effective behavior.
    ///
    /// This profile must not be used for network-provided or otherwise untrusted data.
    pub const fn trusted() -> Self {
        Self {
            max_map_bytes: usize::MAX,
            max_mpq_table_entries: usize::MAX,
            max_mpq_file_bytes: usize::MAX,
            max_mpq_compression_ratio: usize::MAX,
            max_mpq_file_sectors: usize::MAX,
            max_chk_bytes: usize::MAX,
            max_chk_retained_bytes: usize::MAX,
            max_chk_chunks: usize::MAX,
            max_chk_chunks_per_tag: usize::MAX,
            max_merged_chunk_bytes: usize::MAX,
        }
    }
}

impl Default for ResourceLimits {
    /// The CHK limits leave room for real EUD maps: one 5 MB `.scx` the game loads has a 127.5 MB
    /// CHK, nearly all of it the EUD payload in one `STRx` chunk. A CHK is parsed as it streams out
    /// of the archive, so `max_chk_bytes` bounds how much work a parse can take, while memory is
    /// bounded by `max_chk_retained_bytes` (what the parsed [`crate::Chk`] keeps; that map keeps
    /// under 1 MiB, as its payload isn't kept), plus up to `max_merged_chunk_bytes` for each kind
    /// of chunk that has to be merged. A CHK that has to be read whole must fit in
    /// `max_chk_retained_bytes`. `max_mpq_file_bytes` bounds other files read out of the archive.
    fn default() -> Self {
        Self {
            max_map_bytes: 256 * MIB,
            max_mpq_table_entries: 512 * 1024,
            max_mpq_file_bytes: 64 * MIB,
            max_mpq_compression_ratio: 500,
            max_mpq_file_sectors: 128 * 1024,
            max_chk_bytes: 512 * MIB,
            max_chk_retained_bytes: 64 * MIB,
            max_chk_chunks: 64 * 1024,
            max_chk_chunks_per_tag: 64 * 1024,
            max_merged_chunk_bytes: 64 * MIB,
        }
    }
}

/// The resource whose configured limit was exceeded.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Resource {
    MapBytes,
    MpqHashTableEntries,
    MpqBlockTableEntries,
    MpqFileBytes,
    MpqFileSectors,
    MpqSectorOutput,
    MpqSectorExpansion,
    ChkBytes,
    ChkRetainedBytes,
    ChkChunks,
    ChkChunksPerTag,
    MergedChunkBytes,
}

impl Display for Resource {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::MapBytes => "map bytes",
            Self::MpqHashTableEntries => "MPQ hash table entries",
            Self::MpqBlockTableEntries => "MPQ block table entries",
            Self::MpqFileBytes => "MPQ file bytes",
            Self::MpqFileSectors => "MPQ file sectors",
            Self::MpqSectorOutput => "MPQ sector output",
            Self::MpqSectorExpansion => "MPQ sector expansion bytes",
            Self::ChkBytes => "CHK bytes",
            Self::ChkRetainedBytes => "retained CHK bytes",
            Self::ChkChunks => "CHK chunks",
            Self::ChkChunksPerTag => "CHK chunks per tag",
            Self::MergedChunkBytes => "merged CHK bytes",
        })
    }
}

/// A deterministic resource bound or fallible allocation failed.
#[derive(Debug, Error)]
#[non_exhaustive]
pub enum ResourceLimitError {
    #[error("{resource} limit exceeded: observed {observed}, limit {limit}")]
    Exceeded {
        resource: Resource,
        observed: usize,
        limit: usize,
    },
    #[error("failed to reserve capacity for {requested} additional {resource}")]
    Allocation {
        resource: Resource,
        requested: usize,
    },
}

pub(crate) fn ensure_within(
    resource: Resource,
    observed: usize,
    limit: usize,
) -> Result<(), ResourceLimitError> {
    if observed > limit {
        Err(ResourceLimitError::Exceeded {
            resource,
            observed,
            limit,
        })
    } else {
        Ok(())
    }
}

pub(crate) fn allocation_error(resource: Resource, requested: usize) -> ResourceLimitError {
    ResourceLimitError::Allocation {
        resource,
        requested,
    }
}
