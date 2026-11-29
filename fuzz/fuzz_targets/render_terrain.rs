#![no_main]

use broodmap::chk::terrain::{TerrainTileIds, TileId};
use broodmap::chk::tileset::Tileset;
use broodmap_render::{
    ArtPack, ArtStyle, AssetRequest, AssetTier, MemorySource, RenderOptions, TileRect,
    render_terrain,
};
use libfuzzer_sys::fuzz_target;

/// Map width/height are each capped to this range (in tiles), so a render never does more than
/// `MAX_MAP_DIM * MAX_MAP_DIM` tile blits regardless of input.
const MAX_MAP_DIM: u8 = 8;

/// `max_dimension` passed to `RenderOptions`, keeping per-run decode/scale work small even at the
/// largest capped map size and tier's native tile size.
const MAX_OUTPUT_DIM: u32 = 64;

fuzz_target!(|data: &[u8]| {
    // Deterministically carve the input into (width, height, tile IDs, Cv5 bytes, TilesetDds
    // bytes) so the same fuzzer input always builds the same render inputs.
    let Some((&w_byte, rest)) = data.split_first() else {
        return;
    };
    let Some((&h_byte, rest)) = rest.split_first() else {
        return;
    };

    let width = (w_byte % MAX_MAP_DIM) as usize + 1;
    let height = (h_byte % MAX_MAP_DIM) as usize + 1;
    let tile_count = width * height;
    let tile_bytes_len = tile_count * 2;

    let (tile_bytes, remainder) = if rest.len() >= tile_bytes_len {
        rest.split_at(tile_bytes_len)
    } else {
        (rest, &[][..])
    };

    let mut tiles = Vec::with_capacity(tile_count);
    for i in 0..tile_count {
        let lo = tile_bytes.get(i * 2).copied().unwrap_or(0);
        let hi = tile_bytes.get(i * 2 + 1).copied().unwrap_or(0);
        tiles.push(TileId(u16::from_le_bytes([lo, hi])));
    }

    let terrain = TerrainTileIds {
        width,
        height,
        tiles,
    };

    // Split the remaining bytes in half: first half is the Cv5 asset, second half the
    // TilesetDds asset. Both parsers/decoders are permissive, so arbitrary bytes here (short,
    // truncated, or nonsensical) are exactly the interesting case.
    let half = remainder.len() / 2;
    let (cv5_bytes, dds_bytes) = remainder.split_at(half);

    let mut source = MemorySource::new();
    source.insert(AssetRequest::Cv5(Tileset::Jungle), cv5_bytes.to_vec());
    for tier in [AssetTier::Sd, AssetTier::Hd2, AssetTier::Hd] {
        source.insert(
            AssetRequest::TilesetDds(Tileset::Jungle, tier, ArtPack::Standard),
            dds_bytes.to_vec(),
        );
    }

    let region = TileRect {
        x: (w_byte >> 4) as u32,
        y: (h_byte >> 4) as u32,
        width: (w_byte % 5) as u32,
        height: (h_byte % 5) as u32,
    };

    // Pass 1: Original style (exercises the Sd/paletted decode path directly).
    let sd_options = RenderOptions {
        art_style: ArtStyle::Original,
        max_dimension: Some(MAX_OUTPUT_DIM),
        ..Default::default()
    };
    render_whole_and_region(&terrain, &source, &sd_options, region);

    // Pass 2: default style (Remastered), still bounded by max_dimension so this stays cheap
    // even though it resolves to the Hd2 tier's DDS decode path instead.
    let default_options = RenderOptions {
        max_dimension: Some(MAX_OUTPUT_DIM),
        ..Default::default()
    };
    render_whole_and_region(&terrain, &source, &default_options, region);
});

/// Renders the whole map and then `region` of it (possibly hanging off the map's edges, which
/// must clip), and checks the region render is exactly that rectangle of the whole-map render:
/// the guarantee `RenderOptions::region` makes, whatever the asset bytes are. The two renders
/// read the same assets, so they also have to fail together, except that a region entirely off
/// the map renders as an empty image without reading anything.
fn render_whole_and_region(
    terrain: &TerrainTileIds,
    source: &MemorySource,
    options: &RenderOptions,
    region: TileRect,
) {
    let whole = render_terrain(terrain, Tileset::Jungle, source, options);
    let region_options = RenderOptions {
        region: Some(region),
        ..options.clone()
    };
    let part = render_terrain(terrain, Tileset::Jungle, source, &region_options);

    let clipped = region.clip(terrain.width as u32, terrain.height as u32);
    if clipped.is_empty() {
        let part = part.expect("an empty region renders without reading any asset");
        assert_eq!((part.width, part.height), (0, 0));
        return;
    }
    let (whole, part) = match (whole, part) {
        (Ok(whole), Ok(part)) => (whole, part),
        (Err(_), Err(_)) => return,
        (whole, part) => panic!(
            "whole-map render ok: {}, region render ok: {}",
            whole.is_ok(),
            part.is_ok()
        ),
    };

    let ppt = whole.width / terrain.width as u32;
    assert_eq!(
        (part.width, part.height),
        (clipped.width * ppt, clipped.height * ppt)
    );
    let row_bytes = part.width as usize * 4;
    for row in 0..part.height {
        let from = ((clipped.y * ppt + row) * whole.width + clipped.x * ppt) as usize * 4;
        let to = row as usize * row_bytes;
        assert!(
            part.data[to..to + row_bytes] == whole.data[from..from + row_bytes],
            "region {region:?} row {row} differs from the whole-map render"
        );
    }
}
