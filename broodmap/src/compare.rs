//! Comparing two versions of a map by what the game reads from them.
//!
//! Editors write the same map in many ways: chunks in another order, strings renumbered, chunks of
//! their own. So the versions are compared by the meaning of what the game reads, never by their
//! bytes, and what only editors read is left out: the map's name and description, the names of
//! locations and switches, the isometric and editor terrain, and editor and verification chunks.
//! Sound files in the archive aren't compared either, only which ones the triggers play.
//!
//! Placed units are compared one by one, as a program following a map while it's edited can often
//! apply those without loading the map again. Everything else is only told apart by which
//! [MapPart] of the map changed.

use std::borrow::Cow;
use std::collections::HashMap;
use std::hash::{DefaultHasher, Hash, Hasher};

use crate::chk::Chk;
use crate::chk::chunk_type::{ChunkTag, ChunkType};
use crate::chk::placed_units::{PlacedUnit, START_LOCATION_ID, UnitInstanceId, UnitState};
use crate::chk::strings::StringId;
use crate::{
    ChkExtractionError, ResourceLimits, extract_chk_from_map_with, extract_chk_from_map_with_limits,
};

/// The size of a trigger in the TRIG and MBRF chunks.
const TRIGGER_LEN: usize = 2400;
/// Where a trigger's actions start, after its 16 conditions of 20 bytes.
const TRIGGER_ACTIONS_OFFSET: usize = 320;
const TRIGGER_ACTION_LEN: usize = 32;
const TRIGGER_ACTION_COUNT: usize = 64;
/// Where an action keeps the ids of the text it shows and the sound it plays.
const ACTION_STRING_OFFSETS: [usize; 2] = [4, 8];
/// The size of a location in the MRGN chunk, and where in it the id of its name is.
const LOCATION_LEN: usize = 20;
const LOCATION_NAME_OFFSET: usize = 16;
/// Where the UNIS and UNIx chunks keep the ids of the units' names.
const UNIT_NAMES_OFFSET: usize = 3192;
const UNIT_COUNT: usize = 228;

/// A part of a map other than its placed units, as far as comparing two versions goes.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub enum MapPart {
    /// The map's size, tileset or tiles.
    Terrain,
    /// The start locations, which are stored among the placed units.
    StartLocations,
    /// Doodads and other sprites.
    Sprites,
    /// The fog of war the map starts with.
    Fog,
    /// Who controls each player slot, its race and its color.
    Players,
    Forces,
    /// The triggers, and the unit properties they create units with.
    Triggers,
    /// Where the locations are.
    Locations,
    /// The settings of units, upgrades and technologies, and who may use them.
    Rules,
    /// The format version, which decides which chunks are read.
    Version,
    /// The raw strings of a map with EUD triggers, which can keep any data the triggers read there.
    EudData,
}

/// A placed unit by what the game makes of it, without the number the file gives it.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct ComparedUnit {
    pub unit_id: u16,
    pub x: u16,
    pub y: u16,
    pub owner: Option<u8>,
    pub hp_percent: Option<u8>,
    pub shield_percent: Option<u8>,
    pub energy_percent: Option<u8>,
    pub resource_amount: Option<u32>,
    pub hangar_count: Option<u16>,
    pub state: UnitState,
    /// The unit this one is linked to (an addon to its building, one Nydus Canal to the other).
    pub linked_to: Option<LinkedUnit>,
}

/// Which unit a [ComparedUnit] is linked to.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct LinkedUnit {
    pub unit_id: u16,
    pub x: u16,
    pub y: u16,
}

/// How a map differs from another version of it.
#[derive(Debug, Clone, Eq, PartialEq, Default)]
pub struct MapComparison {
    /// The placed units only the first version has, in its order. A unit that was changed or moved
    /// is here as it was and in `added_units` as it is now. Start locations are never listed.
    pub removed_units: Vec<ComparedUnit>,
    /// The placed units only the second version has, in its order.
    pub added_units: Vec<ComparedUnit>,
    /// The other parts of the map that differ, in [MapPart] order.
    pub other_changes: Vec<MapPart>,
}

impl MapComparison {
    /// Whether the game reads the same from both versions.
    pub fn is_same(&self) -> bool {
        self.removed_units.is_empty()
            && self.added_units.is_empty()
            && self.other_changes.is_empty()
    }
}

/// Compares two versions of a map file, `before` and `after`.
///
/// Fails if either isn't a readable map.
pub fn compare_maps(
    before: &[u8],
    after: &[u8],
    limits: &ResourceLimits,
) -> Result<MapComparison, ChkExtractionError> {
    let read = |bytes| extract_chk_from_map_with_limits(bytes, None, None, limits);
    let before_chk = read(before)?.0;
    let after_chk = read(after)?.0;

    let mut comparison = compare_chks(&before_chk, &after_chk);
    // The triggers of such a map can read any byte of its strings. Even without a change they'd
    // notice in the strings the map uses, moving one can change what they read.
    if (before_chk.uses_eud() || after_chk.uses_eud())
        && raw_strings_hash(&before_chk, before, limits)?
            != raw_strings_hash(&after_chk, after, limits)?
    {
        comparison.other_changes.push(MapPart::EudData);
    }
    Ok(comparison)
}

/// Compares everything about two maps but [MapPart::EudData], which a [Chk] may not have kept.
fn compare_chks(before: &Chk, after: &Chk) -> MapComparison {
    let (removed_units, added_units) = differences(compared_units(before), compared_units(after));
    let (removed_starts, added_starts) =
        differences(start_locations(before), start_locations(after));

    let same_chunk = |chunk| before.chunk_data(chunk) == after.chunk_data(chunk);
    // The game reads the first of these a map has, the second being what maps from before Brood War
    // have in its place.
    let same_versioned_chunk = |expansion, original| {
        versioned_chunk(before, expansion, original) == versioned_chunk(after, expansion, original)
    };
    let mut other_changes = Vec::new();
    let mut compare = |part, is_same: bool| {
        if !is_same {
            other_changes.push(part);
        }
    };
    compare(MapPart::Terrain, same_terrain(before, after));
    compare(
        MapPart::StartLocations,
        removed_starts.is_empty() && added_starts.is_empty(),
    );
    compare(MapPart::Sprites, same_sprites(before, after));
    compare(MapPart::Fog, same_chunk(ChunkType::MASK));
    compare(
        MapPart::Players,
        same_chunk(ChunkType::OWNR)
            && same_chunk(ChunkType::SIDE)
            && before.player_colors() == after.player_colors(),
    );
    compare(
        MapPart::Forces,
        before.force_settings() == after.force_settings(),
    );
    compare(
        MapPart::Triggers,
        same_triggers(before, after, ChunkType::TRIG)
            && same_triggers(before, after, ChunkType::MBRF)
            && same_chunk(ChunkType::UPRP),
    );
    compare(MapPart::Locations, locations(before) == locations(after));
    compare(
        MapPart::Rules,
        unit_settings(before) == unit_settings(after)
            && same_versioned_chunk(ChunkType::UPGx, ChunkType::UPGS)
            && same_versioned_chunk(ChunkType::TECx, ChunkType::TECS)
            && same_versioned_chunk(ChunkType::PUPx, ChunkType::UPGR)
            && same_versioned_chunk(ChunkType::PTEx, ChunkType::PTEC)
            && same_chunk(ChunkType::PUNI),
    );
    compare(
        MapPart::Version,
        before.format_version() == after.format_version(),
    );

    MapComparison {
        removed_units,
        added_units,
        other_changes,
    }
}

/// What only `before` has and what only `after` has, both in their own order. Something listed
/// twice in one and once in the other differs once.
fn differences<T: Copy + Eq + Hash>(before: Vec<T>, after: Vec<T>) -> (Vec<T>, Vec<T>) {
    fn without<T: Copy + Eq + Hash>(items: &[T], others: &[T]) -> Vec<T> {
        let mut counts = HashMap::new();
        for &other in others {
            *counts.entry(other).or_insert(0usize) += 1;
        }
        items
            .iter()
            .copied()
            .filter(|item| match counts.get_mut(item) {
                Some(count) if *count > 0 => {
                    *count -= 1;
                    false
                }
                _ => true,
            })
            .collect()
    }
    (without(&before, &after), without(&after, &before))
}

fn placed_units(chk: &Chk) -> &[PlacedUnit] {
    chk.placed_units().map_or(&[], Vec::as_slice)
}

/// The map's placed units, start locations left out.
fn compared_units(chk: &Chk) -> Vec<ComparedUnit> {
    let units = placed_units(chk);
    let by_instance_id: HashMap<UnitInstanceId, &PlacedUnit> =
        units.iter().map(|unit| (unit.instance_id, unit)).collect();
    units
        .iter()
        .filter(|unit| unit.unit_id != START_LOCATION_ID)
        .map(|unit| ComparedUnit {
            unit_id: unit.unit_id,
            x: unit.x,
            y: unit.y,
            owner: unit.owner,
            hp_percent: unit.hp_percent,
            shield_percent: unit.shield_percent,
            energy_percent: unit.energy_percent,
            resource_amount: unit.resource_amount,
            hangar_count: unit.hangar_count,
            state: unit.state,
            linked_to: unit
                .linked_id
                .and_then(|id| by_instance_id.get(&id))
                .map(|linked| LinkedUnit {
                    unit_id: linked.unit_id,
                    x: linked.x,
                    y: linked.y,
                }),
        })
        .collect()
}

/// The owner and place of each start location.
fn start_locations(chk: &Chk) -> Vec<(Option<u8>, u16, u16)> {
    placed_units(chk)
        .iter()
        .filter(|unit| unit.unit_id == START_LOCATION_ID)
        .map(|unit| (unit.owner, unit.x, unit.y))
        .collect()
}

fn same_terrain(before: &Chk, after: &Chk) -> bool {
    before.width() == after.width()
        && before.height() == after.height()
        && before.tileset() == after.tileset()
        && match (before.terrain(), after.terrain()) {
            (Ok(before), Ok(after)) => before.tiles == after.tiles,
            (Err(before), Err(after)) => before == after,
            _ => false,
        }
}

/// Whether both maps have the same sprites, whatever order they're listed in.
fn same_sprites(before: &Chk, after: &Chk) -> bool {
    let sprites = |chk: &Chk| -> Vec<_> {
        chk.sprites()
            .map_or(&[][..], Vec::as_slice)
            .iter()
            .map(|sprite| (sprite.id, sprite.x, sprite.y, sprite.owner, sprite.flags))
            .collect()
    };
    let (removed, added) = differences(sprites(before), sprites(after));
    removed.is_empty() && added.is_empty()
}

fn versioned_chunk(chk: &Chk, expansion: ChunkType, original: ChunkType) -> Option<Cow<'_, [u8]>> {
    chk.chunk_data(expansion)
        .or_else(|| chk.chunk_data(original))
}

/// Takes the ids of the strings at `offsets` out of `data`, returning the strings they stand for.
fn take_strings<'a>(
    chk: &'a Chk,
    data: &mut [u8],
    offsets: impl Iterator<Item = usize>,
    id_len: usize,
) -> Vec<Option<Cow<'a, str>>> {
    offsets
        .map(|offset| {
            let bytes = data.get_mut(offset..offset + id_len)?;
            let id = bytes
                .iter()
                .rev()
                .fold(0usize, |id, &byte| (id << 8) | usize::from(byte));
            bytes.fill(0);
            chk.strings().get(StringId(id))
        })
        .collect()
}

fn same_triggers(before: &Chk, after: &Chk, chunk: ChunkType) -> bool {
    let before_data = before.chunk_data(chunk).unwrap_or_default();
    let after_data = after.chunk_data(chunk).unwrap_or_default();
    let before_triggers = before_data.as_chunks::<TRIGGER_LEN>().0;
    let after_triggers = after_data.as_chunks::<TRIGGER_LEN>().0;
    before_triggers.len() == after_triggers.len()
        && before_triggers.iter().zip(after_triggers).all(
            |(&(mut before_trigger), &(mut after_trigger))| {
                let before_strings = take_trigger_strings(before, &mut before_trigger);
                let after_strings = take_trigger_strings(after, &mut after_trigger);
                before_trigger == after_trigger && before_strings == after_strings
            },
        )
}

/// Takes the ids of the strings its actions use out of a trigger, returning the strings.
fn take_trigger_strings<'a>(
    chk: &'a Chk,
    trigger: &mut [u8; TRIGGER_LEN],
) -> Vec<Option<Cow<'a, str>>> {
    let offsets = (0..TRIGGER_ACTION_COUNT).flat_map(|action| {
        let action = TRIGGER_ACTIONS_OFFSET + action * TRIGGER_ACTION_LEN;
        ACTION_STRING_OFFSETS.map(|offset| action + offset)
    });
    take_strings(chk, trigger, offsets, 4)
}

/// The map's locations without their names. A location that isn't in use is all zeros, and an editor
/// may leave out the ones after the last in use, so those at the end are left out here.
fn locations(chk: &Chk) -> Vec<u8> {
    let mut data = chk
        .chunk_data(ChunkType::MRGN)
        .unwrap_or_default()
        .into_owned();
    for location in data.chunks_mut(LOCATION_LEN) {
        if let Some(name) = location.get_mut(LOCATION_NAME_OFFSET..LOCATION_NAME_OFFSET + 2) {
            name.fill(0);
        }
    }
    while data.last() == Some(&0) {
        data.pop();
    }
    data
}

/// The map's unit settings, and the names they give units. Both are empty if it has none.
fn unit_settings(chk: &Chk) -> (Vec<u8>, Vec<Option<Cow<'_, str>>>) {
    let Some(data) = versioned_chunk(chk, ChunkType::UNIx, ChunkType::UNIS) else {
        return (Vec::new(), Vec::new());
    };
    let mut data = data.into_owned();
    let offsets = (0..UNIT_COUNT).map(|unit| UNIT_NAMES_OFFSET + unit * 2);
    let names = take_strings(chk, &mut data, offsets, 2);
    (data, names)
}

/// A hash of all bytes of the map's strings chunk, `map_bytes` being the file `chk` was read from.
fn raw_strings_hash(
    chk: &Chk,
    map_bytes: &[u8],
    limits: &ResourceLimits,
) -> Result<u64, ChkExtractionError> {
    let mut hasher = DefaultHasher::new();
    for chunk in [ChunkType::STRx, ChunkType::STR] {
        if let Some(data) = chk.chunk_data(chunk) {
            hasher.write(&data);
            break;
        }
        // A chunk too large to have been kept whole is there only once, so where it is in the CHK
        // is where all of its data is.
        let Some(kept) = chk
            .chunks()
            .get(&ChunkTag::from(chunk))
            .and_then(|chunks| chunks.iter().find(|chunk| chunk.kept_sparsely()))
        else {
            continue;
        };
        let range = kept.offset..kept.offset.saturating_add(kept.length);
        let mut position = 0;
        extract_chk_from_map_with(map_bytes, None, None, limits, |piece| {
            let start = range.start.clamp(position, position + piece.len());
            let end = range.end.clamp(position, position + piece.len());
            hasher.write(&piece[start - position..end - position]);
            position += piece.len();
        })?;
        break;
    }
    Ok(hasher.finish())
}

#[cfg(test)]
mod tests {
    use assert_ok::assert_ok;

    use super::*;
    use crate::chk::tests::{chunk, minimal_chk_with_extra};

    const LT: &[u8] = include_bytes!("../assets/lt.scm");
    const LARGE_EUD_STRX: &[u8] = include_bytes!("../assets/large_eud_strx.scx");
    const MINERALS: u16 = 176;

    fn parse(chunks: &[Vec<u8>]) -> Chk {
        assert_ok!(Chk::from_bytes(
            minimal_chk_with_extra(&chunks.concat()),
            None
        ))
    }

    fn compare(before: &[Vec<u8>], after: &[Vec<u8>]) -> MapComparison {
        compare_chks(&parse(before), &parse(after))
    }

    fn assert_same(before: &[Vec<u8>], after: &[Vec<u8>]) {
        assert_eq!(compare(before, after), MapComparison::default());
    }

    /// A placed unit that says who owns it and what it holds.
    fn unit(instance_id: u32, unit_id: u16, place: [u16; 2], owner: u8, amount: u32) -> Vec<u8> {
        let mut data = vec![0; 36];
        data[0..4].copy_from_slice(&instance_id.to_le_bytes());
        data[4..6].copy_from_slice(&place[0].to_le_bytes());
        data[6..8].copy_from_slice(&place[1].to_le_bytes());
        data[8..10].copy_from_slice(&unit_id.to_le_bytes());
        data[14..16].copy_from_slice(&0x11u16.to_le_bytes());
        data[16] = owner;
        data[20..24].copy_from_slice(&amount.to_le_bytes());
        data
    }

    fn linked(mut unit: Vec<u8>, to: u32) -> Vec<u8> {
        unit[32..36].copy_from_slice(&to.to_le_bytes());
        unit
    }

    fn units(units: &[Vec<u8>]) -> Vec<u8> {
        chunk(*b"UNIT", &units.concat())
    }

    /// A strings chunk holding `strings`, numbered from 1.
    fn strings(strings: &[&str]) -> Vec<u8> {
        let mut offset = 2 + strings.len() * 2 + 2;
        let mut table = ((strings.len() + 1) as u16).to_le_bytes().to_vec();
        let mut data = Vec::new();
        for string in strings {
            table.extend_from_slice(&(offset as u16).to_le_bytes());
            data.extend_from_slice(string.as_bytes());
            data.push(0);
            offset += string.len() + 1;
        }
        table.extend_from_slice(&[0, 0]);
        table.extend_from_slice(&data);
        chunk(*b"STR ", &table)
    }

    /// A trigger that shows the text with this id, after waiting this long.
    fn trigger(text: u32, wait: u32) -> Vec<u8> {
        let mut data = vec![0; TRIGGER_LEN];
        let action = &mut data[TRIGGER_ACTIONS_OFFSET..][..TRIGGER_ACTION_LEN];
        action[4..8].copy_from_slice(&text.to_le_bytes());
        action[12..16].copy_from_slice(&wait.to_le_bytes());
        action[26] = 9;
        data
    }

    fn location(right: u32, name: u16) -> Vec<u8> {
        let mut data = vec![0; LOCATION_LEN];
        data[8..12].copy_from_slice(&right.to_le_bytes());
        data[16..18].copy_from_slice(&name.to_le_bytes());
        data
    }

    #[test]
    fn a_map_is_the_same_as_itself() {
        for map in [LT, LARGE_EUD_STRX] {
            let comparison = assert_ok!(compare_maps(map, map, &ResourceLimits::default()));
            assert!(comparison.is_same(), "{comparison:?}");
        }
    }

    #[test]
    fn different_maps_differ() {
        let comparison = assert_ok!(compare_maps(LT, LARGE_EUD_STRX, &ResourceLimits::default()));
        assert!(!comparison.is_same());
        for part in [
            MapPart::Terrain,
            MapPart::StartLocations,
            MapPart::Triggers,
            MapPart::EudData,
        ] {
            assert!(
                comparison.other_changes.contains(&part),
                "{part:?} missing from {:?}",
                comparison.other_changes
            );
        }
    }

    #[test]
    fn unreadable_maps_are_errors() {
        let limits = ResourceLimits::default();
        assert!(compare_maps(LT, &LT[..LT.len() / 2], &limits).is_err());
        assert!(compare_maps(&[], LT, &limits).is_err());
    }

    #[test]
    fn a_change_to_data_kept_sparsely_is_noticed() {
        let limits = ResourceLimits::default();
        let (chk, _) = assert_ok!(extract_chk_from_map_with_limits(
            LARGE_EUD_STRX,
            None,
            None,
            &limits
        ));
        assert!(chk.uses_eud());
        assert!(chk.chunk_data(ChunkType::STRx).is_none());
        let hash = assert_ok!(raw_strings_hash(&chk, LARGE_EUD_STRX, &limits));

        let kept = chk.chunks()[b"STRx"][0];
        let mut expected = DefaultHasher::new();
        let mut data = Vec::new();
        assert_ok!(extract_chk_from_map_with(
            LARGE_EUD_STRX,
            None,
            None,
            &limits,
            |piece| data.extend_from_slice(piece)
        ));
        expected.write(&data[kept.offset..kept.offset + kept.length]);
        assert_eq!(hash, expected.finish());
    }

    #[test]
    fn a_moved_patch_is_removed_and_added() {
        let still = unit(1, MINERALS, [96, 48], 11, 1500);
        let before = [units(&[
            still.clone(),
            unit(2, MINERALS, [160, 48], 11, 1500),
        ])];
        let after = [units(&[still, unit(2, MINERALS, [192, 48], 11, 1500)])];
        let comparison = compare(&before, &after);
        assert_eq!(comparison.other_changes, []);
        let places = |units: &[ComparedUnit]| units.iter().map(|x| (x.x, x.y)).collect::<Vec<_>>();
        assert_eq!(places(&comparison.removed_units), [(160, 48)]);
        assert_eq!(places(&comparison.added_units), [(192, 48)]);
        assert_eq!(comparison.added_units[0].owner, Some(11));
        assert_eq!(comparison.added_units[0].resource_amount, Some(1500));
    }

    #[test]
    fn a_changed_amount_is_removed_and_added() {
        let comparison = compare(
            &[units(&[unit(1, MINERALS, [96, 48], 11, 1500)])],
            &[units(&[unit(1, MINERALS, [96, 48], 11, 8)])],
        );
        assert_eq!(comparison.removed_units[0].resource_amount, Some(1500));
        assert_eq!(comparison.added_units[0].resource_amount, Some(8));
    }

    #[test]
    fn the_same_unit_placed_twice_counts_twice() {
        let patch = |id| unit(id, MINERALS, [96, 48], 11, 1500);
        let comparison = compare(&[units(&[patch(1), patch(2)])], &[units(&[patch(1)])]);
        assert_eq!(comparison.removed_units.len(), 1);
        assert_eq!(comparison.added_units, []);
    }

    #[test]
    fn units_in_another_order_with_other_numbers_are_the_same() {
        let main = [1000, 1000];
        let addon = [1100, 1000];
        assert_same(
            &[units(&[
                linked(unit(1, 106, main, 0, 0), 2),
                linked(unit(2, 107, addon, 0, 0), 1),
                unit(3, MINERALS, [96, 48], 11, 1500),
            ])],
            &[units(&[
                unit(70, MINERALS, [96, 48], 11, 1500),
                linked(unit(71, 107, addon, 0, 0), 72),
                linked(unit(72, 106, main, 0, 0), 71),
            ])],
        );
    }

    #[test]
    fn a_unit_linked_to_another_place_differs() {
        let nydus = |id, x, to| linked(unit(id, 134, [x, 500], 0, 0), to);
        let comparison = compare(
            &[units(&[nydus(1, 100, 2), nydus(2, 200, 1)])],
            &[units(&[nydus(1, 100, 2), nydus(2, 300, 1)])],
        );
        assert_eq!(comparison.removed_units.len(), 2);
        assert_eq!(comparison.added_units.len(), 2);
    }

    #[test]
    fn a_moved_start_location_is_no_placed_unit() {
        let start = |x| units(&[unit(1, START_LOCATION_ID, [x, 500], 0, 0)]);
        let comparison = compare(&[start(100)], &[start(200)]);
        assert_eq!(comparison.removed_units, []);
        assert_eq!(comparison.added_units, []);
        assert_eq!(comparison.other_changes, [MapPart::StartLocations]);
    }

    #[test]
    fn each_part_is_told_apart() {
        let cases = [
            (MapPart::Terrain, *b"MTXM", vec![1, 0], vec![2, 0]),
            (MapPart::Terrain, *b"ERA ", vec![0, 0], vec![4, 0]),
            (
                MapPart::Sprites,
                *b"THG2",
                vec![0; 10],
                vec![1, 0, 0, 0, 0, 0, 0, 0, 0, 0],
            ),
            (MapPart::Fog, *b"MASK", vec![255; 4], vec![0; 4]),
            (MapPart::Players, *b"OWNR", vec![6; 12], vec![5; 12]),
            (MapPart::Players, *b"SIDE", vec![5; 12], vec![1; 12]),
            (
                MapPart::Players,
                *b"COLR",
                vec![0, 1, 2, 3, 4, 5, 6, 7],
                vec![7; 8],
            ),
            (MapPart::Forces, *b"FORC", vec![0; 20], vec![1; 20]),
            (MapPart::Triggers, *b"TRIG", trigger(0, 1), trigger(0, 2)),
            (MapPart::Triggers, *b"UPRP", vec![0; 20], vec![1; 20]),
            (MapPart::Locations, *b"MRGN", location(1, 0), location(2, 0)),
            (MapPart::Rules, *b"PTEx", vec![0; 4], vec![1; 4]),
            (
                MapPart::Version,
                *b"VER ",
                205u16.to_le_bytes().to_vec(),
                59u16.to_le_bytes().to_vec(),
            ),
        ];
        for (part, tag, before, after) in cases {
            let comparison = compare(&[chunk(tag, &before)], &[chunk(tag, &after)]);
            assert_eq!(comparison.other_changes, [part], "{part:?}");
            assert_same(&[chunk(tag, &before)], &[chunk(tag, &before)]);
        }
    }

    #[test]
    fn renumbered_strings_are_the_same() {
        let force = |id: u16| {
            let mut data = vec![0; 20];
            data[8..10].copy_from_slice(&id.to_le_bytes());
            chunk(*b"FORC", &data)
        };
        let unit_names = |id: u16| {
            let mut data = vec![1; 4168];
            data[UNIT_NAMES_OFFSET..UNIT_NAMES_OFFSET + UNIT_COUNT * 2].fill(0);
            data[UNIT_NAMES_OFFSET..UNIT_NAMES_OFFSET + 2].copy_from_slice(&id.to_le_bytes());
            data[0] = 0;
            chunk(*b"UNIx", &data)
        };
        let map = |names: &[&str], ids: [u16; 3]| {
            [
                strings(names),
                chunk(*b"TRIG", &trigger(ids[0].into(), 5)),
                force(ids[1]),
                unit_names(ids[2]),
            ]
        };
        let before = map(&["Hello", "Defenders", "Hero"], [1, 2, 3]);
        assert_same(
            &before,
            &map(&["Hero", "unused", "Hello", "Defenders"], [3, 4, 1]),
        );
        let comparison = compare(&before, &map(&["Bye", "Attackers", "Villain"], [1, 2, 3]));
        assert_eq!(
            comparison.other_changes,
            [MapPart::Forces, MapPart::Triggers, MapPart::Rules]
        );
    }

    #[test]
    fn what_only_editors_read_is_left_out() {
        let map = |names: &[&str], editor_data: u8, locations: Vec<Vec<u8>>| {
            [
                strings(names),
                chunk(*b"SPRP", &[1, 0, 2, 0]),
                chunk(*b"ISOM", &[editor_data; 8]),
                chunk(*b"TILE", &[editor_data; 8]),
                chunk(*b"DD2 ", &[editor_data; 8]),
                chunk(*b"IOWN", &[editor_data; 12]),
                chunk(*b"SWNM", &[editor_data; 4]),
                chunk(*b"Edit", &[editor_data; 4]),
                chunk(*b"MRGN", &locations.concat()),
            ]
        };
        assert_same(
            &map(
                &["Old name", "Old description"],
                1,
                vec![location(64, 1), location(0, 0)],
            ),
            &map(&["Name", "Description"], 2, vec![location(64, 2)]),
        );
    }

    #[test]
    fn sprites_in_another_order_are_the_same() {
        let sprite = |x: u8| vec![1, 0, x, 0, 5, 0, 11, 0, 0, 0x10];
        assert_same(
            &[chunk(*b"THG2", &[sprite(1), sprite(2)].concat())],
            &[chunk(*b"THG2", &[sprite(2), sprite(1)].concat())],
        );
    }

    #[test]
    fn tiles_past_the_end_of_the_map_do_not_matter() {
        // The map is 64x64, and the chunk goes on past its last tile.
        let mut tiles = vec![1; 64 * 64 * 2];
        let before = chunk(*b"MTXM", &tiles);
        tiles.extend_from_slice(&[9; 20]);
        assert_same(&[before], &[chunk(*b"MTXM", &tiles)]);
    }
}
