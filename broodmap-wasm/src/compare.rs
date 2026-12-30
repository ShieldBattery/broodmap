//! Comparing two versions of a map (see [`broodmap::compare`]), without rendering anything.

use broodmap::ResourceLimits;
use broodmap::chk::placed_units::UnitState;
use broodmap::compare::{ComparedUnit, LinkedUnit, MapComparison, MapPart, compare_maps};
use serde::Serialize;
use wasm_bindgen::prelude::*;

use crate::{LimitOptions, error_chain};

#[wasm_bindgen(typescript_custom_section)]
const MAP_COMPARISON_TYPES: &str = r#"
/** The JSON `compareMapsJson` returns. See the README. */
export interface MapComparison {
    removedUnits: ComparedUnit[];
    addedUnits: ComparedUnit[];
    otherChanges: MapPart[];
}

/** A placed unit. What the map leaves to the game's defaults is `null`. */
export interface ComparedUnit {
    unitId: number;
    x: number;
    y: number;
    owner: number | null;
    hpPercent: number | null;
    shieldPercent: number | null;
    energyPercent: number | null;
    resourceAmount: number | null;
    hangarCount: number | null;
    cloaked: boolean;
    burrowed: boolean;
    inTransit: boolean;
    hallucinated: boolean;
    invincible: boolean;
    linkedTo: { unitId: number; x: number; y: number } | null;
}

export type MapPart =
    | "terrain"
    | "startLocations"
    | "sprites"
    | "fog"
    | "players"
    | "forces"
    | "triggers"
    | "locations"
    | "rules"
    | "version"
    | "eudData";
"#;

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
struct ComparisonJson {
    removed_units: Vec<UnitJson>,
    added_units: Vec<UnitJson>,
    other_changes: Vec<&'static str>,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
struct UnitJson {
    unit_id: u16,
    x: u16,
    y: u16,
    owner: Option<u8>,
    hp_percent: Option<u8>,
    shield_percent: Option<u8>,
    energy_percent: Option<u8>,
    resource_amount: Option<u32>,
    hangar_count: Option<u16>,
    cloaked: bool,
    burrowed: bool,
    in_transit: bool,
    hallucinated: bool,
    invincible: bool,
    linked_to: Option<LinkedUnitJson>,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
struct LinkedUnitJson {
    unit_id: u16,
    x: u16,
    y: u16,
}

impl From<ComparedUnit> for UnitJson {
    fn from(unit: ComparedUnit) -> Self {
        UnitJson {
            unit_id: unit.unit_id,
            x: unit.x,
            y: unit.y,
            owner: unit.owner,
            hp_percent: unit.hp_percent,
            shield_percent: unit.shield_percent,
            energy_percent: unit.energy_percent,
            resource_amount: unit.resource_amount,
            hangar_count: unit.hangar_count,
            cloaked: unit.state.contains(UnitState::CLOAKED),
            burrowed: unit.state.contains(UnitState::BURROWED),
            in_transit: unit.state.contains(UnitState::IN_TRANSIT),
            hallucinated: unit.state.contains(UnitState::HALLUCINATED),
            invincible: unit.state.contains(UnitState::INVINCIBLE),
            linked_to: unit
                .linked_to
                .map(|LinkedUnit { unit_id, x, y }| LinkedUnitJson { unit_id, x, y }),
        }
    }
}

fn part_name(part: MapPart) -> &'static str {
    match part {
        MapPart::Terrain => "terrain",
        MapPart::StartLocations => "startLocations",
        MapPart::Sprites => "sprites",
        MapPart::Fog => "fog",
        MapPart::Players => "players",
        MapPart::Forces => "forces",
        MapPart::Triggers => "triggers",
        MapPart::Locations => "locations",
        MapPart::Rules => "rules",
        MapPart::Version => "version",
        MapPart::EudData => "eudData",
    }
}

impl From<MapComparison> for ComparisonJson {
    fn from(comparison: MapComparison) -> Self {
        let units = |units: Vec<ComparedUnit>| units.into_iter().map(UnitJson::from).collect();
        ComparisonJson {
            removed_units: units(comparison.removed_units),
            added_units: units(comparison.added_units),
            other_changes: comparison
                .other_changes
                .into_iter()
                .map(part_name)
                .collect(),
        }
    }
}

/// Compares two versions of a `.scm`/`.scx` map file by what the game reads from them, and returns
/// a `MapComparison` as JSON: the placed units only one of them has, and which other parts differ.
/// How an editor wrote the files and what only editors read is left out. `options` is
/// `MapLimitOptions` JSON. Throws if either file isn't a readable map.
#[wasm_bindgen(js_name = compareMapsJson)]
pub fn compare_maps_json(
    before: &[u8],
    after: &[u8],
    options: Option<String>,
) -> Result<String, String> {
    let limits: ResourceLimits = LimitOptions::parse(options.as_deref())?.limits();
    let comparison = compare_maps(before, after, &limits)
        .map_err(|e| format!("failed to parse map: {}", error_chain(&e)))?;
    serde_json::to_string(&ComparisonJson::from(comparison)).map_err(|e| e.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    const LT: &[u8] = include_bytes!("../../broodmap/assets/lt.scm");

    #[test]
    fn a_map_compared_with_itself_has_no_changes() {
        assert_eq!(
            compare_maps_json(LT, LT, None).unwrap(),
            r#"{"removedUnits":[],"addedUnits":[],"otherChanges":[]}"#
        );
    }

    #[test]
    fn units_are_written_as_the_declared_types_have_them() {
        let comparison = MapComparison {
            removed_units: vec![ComparedUnit {
                unit_id: 107,
                x: 100,
                y: 200,
                owner: None,
                hp_percent: Some(50),
                shield_percent: None,
                energy_percent: None,
                resource_amount: Some(1500),
                hangar_count: None,
                state: UnitState::BURROWED | UnitState::INVINCIBLE,
                linked_to: Some(LinkedUnit {
                    unit_id: 106,
                    x: 1,
                    y: 2,
                }),
            }],
            added_units: vec![],
            other_changes: vec![MapPart::StartLocations, MapPart::EudData],
        };
        let json = serde_json::to_value(ComparisonJson::from(comparison)).unwrap();
        assert_eq!(
            json,
            serde_json::json!({
                "removedUnits": [{
                    "unitId": 107, "x": 100, "y": 200, "owner": null,
                    "hpPercent": 50, "shieldPercent": null, "energyPercent": null,
                    "resourceAmount": 1500, "hangarCount": null,
                    "cloaked": false, "burrowed": true, "inTransit": false,
                    "hallucinated": false, "invincible": true,
                    "linkedTo": { "unitId": 106, "x": 1, "y": 2 },
                }],
                "addedUnits": [],
                "otherChanges": ["startLocations", "eudData"],
            })
        );
    }
}
