pub mod chk;
pub mod compare;
pub mod limits;
pub mod mpq;

pub use chk::strings::StringEncoding;
pub use chk::{Chk, ChkParser};
pub use limits::{Resource, ResourceLimitError, ResourceLimits};
use mpq::SizeCap;
pub use mpq::{Mpq, MpqFile};
use thiserror::Error;

#[derive(Error, Debug)]
pub enum ChkExtractionError {
    #[error("Failed to read MPQ")]
    MpqError(#[from] mpq::MpqError),
    #[error("Failed to read CHK")]
    ChkError(#[from] chk::ChkError),
    #[error("Failed to find CHK in MPQ")]
    ChkNotFound,
}

pub const CHK_PATH: &str = "staredit\\scenario.chk";

/// Extracts a CHK from an MPQ file. This does all the necessary steps to get map information given
/// a map file (excluding getting associated files, such as sounds. These can be retrieved through
/// the resulting [Mpq] object).
///
/// This function behaves similarly to SC:R's map loading process as far as locale goes. If a locale
/// is specified, it will be searched first, followed by the neutral locale (0).
///
/// If a `str_encoding` is specified, any strings in the CHK will be decoded using it. If not, the
/// string encoding will be automatically determined based on the contents of the file.
pub fn extract_chk_from_map(
    map_bytes: &[u8],
    locale: Option<u16>,
    str_encoding: Option<StringEncoding>,
) -> Result<(Chk, Mpq<'_>), ChkExtractionError> {
    extract_chk_from_map_with_limits(map_bytes, locale, str_encoding, &ResourceLimits::default())
}

/// Extracts and parses a CHK using explicit resource limits.
///
/// The CHK is parsed as it's decompressed (see [ChkParser]), so it's never held in memory whole
/// unless the parser can't stream it (see [chk::ChkError::NeedsRandomAccess]). Every sector is
/// still decompressed, as SC:R reads the whole file and rejects the map if any of it is corrupt,
/// even data it then ignores. [ResourceLimits::max_chk_bytes] bounds the CHK's size in place of
/// [ResourceLimits::max_mpq_file_bytes]; when it has to be read whole, it's bounded by
/// [ResourceLimits::max_chk_retained_bytes] as well.
pub fn extract_chk_from_map_with_limits<'a>(
    map_bytes: &'a [u8],
    locale: Option<u16>,
    str_encoding: Option<StringEncoding>,
    limits: &ResourceLimits,
) -> Result<(Chk, Mpq<'a>), ChkExtractionError> {
    extract_chk(map_bytes, locale, str_encoding, limits, None)
}

/// Extracts and parses a CHK like [extract_chk_from_map_with_limits], also passing every byte of
/// the CHK to `chk_bytes` exactly once, in order, as it's decompressed. This is for callers that
/// need something from the raw CHK (such as a hash of it) without holding all of it.
///
/// If the CHK turns out to need reading whole, the rest of it is still streamed to `chk_bytes`
/// first, then it's read again for parsing without calling `chk_bytes`. If extraction fails,
/// `chk_bytes` may have seen only part of the CHK.
pub fn extract_chk_from_map_with<'a>(
    map_bytes: &'a [u8],
    locale: Option<u16>,
    str_encoding: Option<StringEncoding>,
    limits: &ResourceLimits,
    mut chk_bytes: impl FnMut(&[u8]),
) -> Result<(Chk, Mpq<'a>), ChkExtractionError> {
    extract_chk(
        map_bytes,
        locale,
        str_encoding,
        limits,
        Some(&mut chk_bytes),
    )
}

/// Takes the raw bytes of a CHK as they're read (see [extract_chk_from_map_with]).
type ChkObserver<'o> = &'o mut dyn FnMut(&[u8]);

fn extract_chk<'a>(
    map_bytes: &'a [u8],
    locale: Option<u16>,
    str_encoding: Option<StringEncoding>,
    limits: &ResourceLimits,
    observer: Option<ChkObserver<'_>>,
) -> Result<(Chk, Mpq<'a>), ChkExtractionError> {
    let mpq =
        Mpq::from_bytes_with_limits(map_bytes, limits).map_err(ChkExtractionError::MpqError)?;
    let chk = read_chk(&mpq, locale, str_encoding, limits, observer)?;
    Ok((chk, mpq))
}

/// Streams the CHK out of `mpq` into a [ChkParser], falling back to reading it whole if the parser
/// can't follow it. See [extract_chk_from_map_with_limits] and [extract_chk_from_map_with].
fn read_chk(
    mpq: &Mpq<'_>,
    locale: Option<u16>,
    str_encoding: Option<StringEncoding>,
    limits: &ResourceLimits,
    mut observer: Option<ChkObserver<'_>>,
) -> Result<Chk, ChkExtractionError> {
    let not_found = |e| match e {
        mpq::MpqError::FileNotFound => ChkExtractionError::ChkNotFound,
        e => ChkExtractionError::MpqError(e),
    };
    // `max_mpq_file_bytes` bounds the memory of files read whole. The parser keeps only what
    // `max_chk_retained_bytes` allows, so what bounds the streamed CHK is how much of it the
    // parser may process.
    let size_cap = SizeCap {
        limit: limits.max_chk_bytes,
        resource: Resource::ChkBytes,
    };
    let mut file = mpq
        .open_file_with_size_cap(CHK_PATH, locale, size_cap)
        .map_err(not_found)?;
    let mut parser = ChkParser::new(str_encoding, limits);

    let mut needs_random_access = false;
    loop {
        // Every sector is decompressed, even ones holding only data the parser discards: SC:R
        // reads the whole CHK and fails the map load if any of it can't be read.
        //
        // The sink can't return errors, so it stops feeding at the first one and leaves it here
        let mut parse_error = None;
        let feeding = !needs_random_access;
        let more = file.read_sector(|piece| {
            if let Some(observer) = observer.as_deref_mut() {
                observer(piece);
            }
            if feeding
                && parse_error.is_none()
                && let Err(e) = parser.feed(piece)
            {
                parse_error = Some(e);
            }
        })?;
        match parse_error {
            None => {}
            Some(chk::ChkError::NeedsRandomAccess) => {
                needs_random_access = true;
                // An observer still gets the rest of the CHK before it's read again
                if observer.is_none() {
                    break;
                }
            }
            Some(e) => return Err(e.into()),
        }
        if !more {
            break;
        }
    }

    if needs_random_access {
        drop(parser);
        // Read whole, the CHK is all kept, so it's bounded by what may be kept as well as by what
        // may be processed
        let size_cap = if limits.max_chk_retained_bytes < limits.max_chk_bytes {
            SizeCap {
                limit: limits.max_chk_retained_bytes,
                resource: Resource::ChkRetainedBytes,
            }
        } else {
            SizeCap {
                limit: limits.max_chk_bytes,
                resource: Resource::ChkBytes,
            }
        };
        let data = mpq
            .read_file_with_size_cap(CHK_PATH, locale, size_cap)
            .map_err(not_found)?;
        Ok(Chk::from_whole_buffer_with_limits(
            data,
            str_encoding,
            limits,
        )?)
    } else {
        Ok(parser.finish()?)
    }
}

#[cfg(test)]
mod tests {
    use assert_ok::assert_ok;

    use super::*;
    use crate::chk::tests::{
        assert_same_outcome, chk_with_backward_jump, chunk, minimal_chk_with_extra, outcome,
        whole_buffer_limits,
    };
    use crate::mpq::MpqBlockFlags;
    use crate::mpq::tests::{sectored_file, single_file_mpq, zlib_sector};

    const LT: &[u8] = include_bytes!("../assets/lt.scm");
    const LARGE_EUD_STRX: &[u8] = include_bytes!("../assets/large_eud_strx.scx");

    /// Runs `extract` with an observer, asserting that the observer gets exactly the bytes
    /// `mpq.read_file` returns for the CHK, and that the result is what parsing those gives.
    fn assert_observer_sees_the_chk(
        mpq: &Mpq<'_>,
        extract: impl FnOnce(&mut dyn FnMut(&[u8])) -> Result<Chk, ChkExtractionError>,
    ) {
        let expected = assert_ok!(mpq.read_file(CHK_PATH, None));
        let mut position = 0;
        let mut matches = true;
        let chk = assert_ok!(extract(&mut |piece: &[u8]| {
            matches &= expected.get(position..position + piece.len()) == Some(piece);
            position += piece.len();
        }));
        assert!(matches);
        assert_eq!(position, expected.len());

        let actual = outcome(Ok(chk));
        let expected = outcome(Chk::from_bytes(expected, None));
        assert_same_outcome(&actual, &expected, "extracted with an observer");
    }

    #[test]
    fn observer_sees_the_whole_chk() {
        for map in [LT, LARGE_EUD_STRX] {
            // Read whole for comparison, the 127 MB CHK is over the default file size limit
            let mpq = assert_ok!(Mpq::from_bytes_with_limits(map, &whole_buffer_limits()));
            assert_observer_sees_the_chk(&mpq, |observer| {
                extract_chk_from_map_with(map, None, None, &ResourceLimits::default(), observer)
                    .map(|(chk, _)| chk)
            });
        }
    }

    /// The sectors of a compressed file holding `data`. As in a real archive, a sector that
    /// compression wouldn't shrink is stored as it is.
    fn compressed_sectors(data: &[u8], sector_size: usize) -> Vec<Vec<u8>> {
        data.chunks(sector_size)
            .map(|data| {
                let sector = zlib_sector(data);
                if sector.len() < data.len() {
                    sector
                } else {
                    data.to_vec()
                }
            })
            .collect()
    }

    /// An archive holding `chk` as its only file, compressed in 4 KiB sectors.
    fn compressed_archive(chk: &[u8]) -> Vec<u8> {
        sectored_file(&compressed_sectors(chk, 4096))
    }

    #[test]
    fn observer_sees_the_whole_chk_when_it_has_to_be_read_again() {
        let chk = chk_with_backward_jump();
        let archive = compressed_archive(&chk);
        let limits = ResourceLimits::default();
        let mpq = single_file_mpq(
            &archive,
            MpqBlockFlags::COMPRESSED,
            3,
            chk.len() as u32,
            limits,
        );
        assert_observer_sees_the_chk(&mpq, |observer| {
            read_chk(&mpq, None, None, &limits, Some(observer))
        });

        let expected = outcome(Chk::from_bytes(chk, None));
        let actual = outcome(
            read_chk(&mpq, None, None, &limits, None).map_err(|e| match e {
                ChkExtractionError::ChkError(e) => e,
                e => panic!("{e:?}"),
            }),
        );
        assert_same_outcome(&actual, &expected, "extracted without an observer");
    }

    #[test]
    fn corrupt_sectors_fail_extraction_even_if_their_data_is_ignored() {
        // 512-byte sectors. The `FORC` chunk's data runs from byte 50 to 2050, and only the first
        // 20 bytes of it are kept, so sectors 1-3 hold nothing the parser keeps. Sector 2 is
        // corrupt. SC:R reads the whole CHK and rejects the map, so extraction has to fail too.
        let chk = minimal_chk_with_extra(
            &[chunk(*b"FORC", &[1; 2000]), chunk(*b"MASK", &[b'a'; 300])].concat(),
        );
        assert_eq!(chk.len(), 2358);
        let mut sectors = compressed_sectors(&chk, 512);
        for byte in &mut sectors[2][3..] {
            *byte ^= 0x55;
        }
        let archive = sectored_file(&sectors);
        let limits = ResourceLimits::default();
        let mpq = single_file_mpq(
            &archive,
            MpqBlockFlags::COMPRESSED,
            0,
            chk.len() as u32,
            limits,
        );
        let expected = format!("{:?}", mpq.read_file(CHK_PATH, None).unwrap_err());

        let mut observed = 0;
        let observer: &mut dyn FnMut(&[u8]) = &mut |piece| observed += piece.len();
        for observer in [None, Some(observer)] {
            match read_chk(&mpq, None, None, &limits, observer) {
                Err(ChkExtractionError::MpqError(e)) => assert_eq!(format!("{e:?}"), expected),
                result => panic!("{result:?}"),
            }
        }
        // The observer saw the sectors before the corrupt one
        assert!((1024..2358).contains(&observed), "{observed}");
    }

    #[test]
    fn streamed_chk_is_bounded_by_the_chk_limit() {
        let chk = minimal_chk_with_extra(&chunk(*b"FORC", &[1; 2000]));
        let archive = compressed_archive(&chk);
        // The CHK is larger than files read whole may be, but within what the parser may process
        let limits = ResourceLimits {
            max_mpq_file_bytes: 1024,
            max_chk_bytes: chk.len(),
            ..ResourceLimits::default()
        };
        let mpq = single_file_mpq(
            &archive,
            MpqBlockFlags::COMPRESSED,
            3,
            chk.len() as u32,
            limits,
        );
        assert!(mpq.read_file(CHK_PATH, None).is_err());
        assert_ok!(read_chk(&mpq, None, None, &limits, None));

        let limits = ResourceLimits {
            max_chk_bytes: chk.len() - 1,
            ..limits
        };
        let result = read_chk(&mpq, None, None, &limits, None);
        assert!(
            matches!(
                result,
                Err(ChkExtractionError::MpqError(mpq::MpqError::ResourceLimit(
                    ResourceLimitError::Exceeded {
                        resource: Resource::ChkBytes,
                        ..
                    }
                )))
            ),
            "{result:?}"
        );
    }
}
