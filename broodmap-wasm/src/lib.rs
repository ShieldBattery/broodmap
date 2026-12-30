//! Browser bindings for broodmap's preview renderer and terrain analysis: parse a map, learn which assets it needs
//! (the two-round prefetch API), feed fetched bytes back in, render.
//!
//! The render core is sync while browser fetches are async, so the flow is
//! prefetch-then-render over a [`MemorySource`] (see `docs/render-design.md`, "Data sources"):
//!
//! ```js
//! const map = new MapRenderer(mapBytes);
//! const opts = JSON.stringify({ style: "original", size: 1024 });
//! for (const path of map.requiredAssets(opts)) {
//!     map.addAsset(path, await fetchBytes(`${assetBase}/${path}`));
//! }
//! for (const path of map.requiredGraphics(opts)) {
//!     map.addAsset(path, await fetchBytes(`${assetBase}/${path}`));
//! }
//! const image = map.renderRgba(opts); // or renderPng(opts) / minimapPng(opts) / planJson(opts)
//! ```
//!
//! Where a SC:R install is readable synchronously (Node, Electron), a [`CascStorage`] replaces
//! the prefetch: `map.loadAssets(storage, opts)` reads both rounds straight from the install's
//! CASC storage, sharing decoded assets across maps.
//!
//! Analysis is independent of artwork: `requiredMapAnalysisAssets()` names CV5, VF4, and
//! units.dat for `analyzeMap(cv5, vf4, units)`, returning an owned [`TerrainAnalysis`] snapshot.
//! Use `cellFlags()` for overlays and `routeJson()` for point-grid routes; `setObstaclesEnabled()`
//! switches between static map obstacles and terrain alone. `clearancePixels()` gives an owned
//! row-major `Uint16Array` of square clearance radii in logical pixels for the active grid.
//! `findBasesJson("{}")` discovers stock
//! resource-base candidates; `baseRouteJson(a, b)` compares their ground/air distances.
//! `requiredAnalysisAssets()` and
//! `analyzeTerrain(cv5, vf4)` provide the terrain-only subset. These methods accept bytes directly,
//! without `addAsset`, and do not establish exact engine pathing or building placement legality.
//!
//! Asset keys are the CASC catalog paths (`AssetRequest::casc_path`), which double as URL
//! suffixes: a directory produced by `broodmap-cli fetch-assets` served statically is a
//! complete asset origin. Assets that fail to fetch can simply be skipped — a missing anim/GRP
//! degrades that one drawable, exactly like the native renderer.
//!
//! Options are a JSON string mirroring the CLI's flags (all fields optional; the
//! `MapRenderOptions` TypeScript interface):
//! `{ "style": "original"|"remastered"|"cartooned", "unitStyle": ..., "size": 1024,
//! "maxOutputPixels": 67108864, "region": { "x": 0, "y": 0, "width": 16, "height": 16 },
//! "startLocations": "block"|"sprite"|"hidden", "asPlaced": false, "showCritters": true,
//! "showResources": true, "showDoodads": true, "showNeutralBuildings": true,
//! "showShadows": true, "terrainOnly": false, "scale": 4 }` (`scale` is minimap-only).
//!
//! `region` (map tiles) renders just that rectangle of the map, pixel-identical to the same
//! rectangle of the whole-map render with the same options — for tiled, zoomable viewers that
//! never hold a whole full-resolution map. Fetch assets with the options *without* `region` to
//! cover every region at once; with it, only that region's art is listed.

mod analysis;
mod casc;
mod compare;
mod summary;

pub use analysis::{AreaSnapshot, BaseTopologyJob, RegionSnapshot, TerrainAnalysis};
pub use casc::CascStorage;
pub use compare::compare_maps_json;
pub use summary::summarize_map_json;

use std::collections::HashMap;
use std::sync::Arc;

use casc::ReadFailure;

use wasm_bindgen::prelude::*;

use broodmap::chk::Chk;
use broodmap::{ResourceLimits, extract_chk_from_map_with_limits};
use broodmap_render::{
    ArtStyle, AssetRequest, GameData, MemorySource, MinimapOptions, RenderOptions, StartLocations,
    TileRect, UnitFilter, plan_chk_preview, render_chk_minimap, render_chk_preview, render_terrain,
    required_preview_assets_for_chk, required_preview_graphics_for_chk,
};

#[wasm_bindgen(typescript_custom_section)]
const RENDER_OPTIONS_TYPES: &str = r#"
/**
 * Render options, passed as JSON to `MapRenderer`'s `requiredAssets`, `requiredGraphics`,
 * `loadAssets`, `renderRgba`, `renderPng`, `planJson`, `minimapRgba` and `minimapPng`. Every
 * field is optional. See the README's option table.
 */
export interface MapRenderOptions {
    style?: "original" | "remastered" | "cartooned" | "carbot";
    unitStyle?: "original" | "remastered" | "cartooned" | "carbot";
    size?: number;
    maxOutputPixels?: number;
    region?: MapRegion;
    startLocations?: "block" | "sprite" | "hidden";
    asPlaced?: boolean;
    showCritters?: boolean;
    showResources?: boolean;
    showDoodads?: boolean;
    showNeutralBuildings?: boolean;
    showShadows?: boolean;
    terrainOnly?: boolean;
    scale?: number;
}

/** A rectangle of a map in tiles: `MapRenderOptions.region`. */
export interface MapRegion {
    x: number;
    y: number;
    width: number;
    height: number;
}
"#;

/// The JSON options object (see the module docs). Every field is optional; defaults match the
/// library's own ([`RenderOptions::default`] plus `scale: 1`).
#[derive(Debug, Default, serde::Deserialize)]
#[serde(rename_all = "camelCase", default, deny_unknown_fields)]
struct JsOptions {
    style: Option<String>,
    unit_style: Option<String>,
    size: Option<u32>,
    max_output_pixels: Option<u32>,
    region: Option<JsRegion>,
    start_locations: Option<String>,
    as_placed: bool,
    show_critters: Option<bool>,
    show_resources: Option<bool>,
    show_doodads: Option<bool>,
    show_neutral_buildings: Option<bool>,
    show_shadows: Option<bool>,
    terrain_only: bool,
    /// Minimap only: the integer upscale of the native (<= 128 px) minimap image.
    scale: Option<u32>,
}

/// The JSON `region` object: a rectangle of the map in tiles.
#[derive(Debug, Clone, Copy, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct JsRegion {
    x: u32,
    y: u32,
    width: u32,
    height: u32,
}

impl JsOptions {
    fn parse(json: &str) -> Result<JsOptions, String> {
        if json.trim().is_empty() {
            return Ok(JsOptions::default());
        }
        serde_json::from_str(json).map_err(|e| format!("invalid options: {e}"))
    }

    fn render_options(&self) -> Result<RenderOptions, String> {
        let defaults = RenderOptions::default();
        Ok(RenderOptions {
            art_style: parse_style(self.style.as_deref())?.unwrap_or_default(),
            unit_style: parse_style(self.unit_style.as_deref())?,
            max_dimension: self.size.or(Some(1024)),
            max_output_pixels: self.max_output_pixels.unwrap_or(defaults.max_output_pixels),
            region: self.region.map(|r| TileRect {
                x: r.x,
                y: r.y,
                width: r.width,
                height: r.height,
            }),
            start_locations: self.start_locations()?,
            unit_filter: self.unit_filter(),
            show_critters: self.show_critters.unwrap_or(defaults.show_critters),
            show_resources: self.show_resources.unwrap_or(defaults.show_resources),
            show_doodad_sprites: self.show_doodads.unwrap_or(defaults.show_doodad_sprites),
            show_neutral_buildings: self
                .show_neutral_buildings
                .unwrap_or(defaults.show_neutral_buildings),
            show_shadows: self.show_shadows.unwrap_or(defaults.show_shadows),
        })
    }

    fn minimap_options(&self) -> Result<MinimapOptions, String> {
        Ok(MinimapOptions {
            scale: self.scale.unwrap_or(1),
            start_locations: self.start_locations()?,
            unit_filter: self.unit_filter(),
            ..Default::default()
        })
    }

    fn start_locations(&self) -> Result<StartLocations, String> {
        match self.start_locations.as_deref() {
            None => Ok(StartLocations::default()),
            Some("block") => Ok(StartLocations::ColorBlock),
            Some("sprite") => Ok(StartLocations::Sprite),
            Some("hidden") => Ok(StartLocations::Hidden),
            Some(other) => Err(format!(
                "unknown startLocations \"{other}\" (expected block, sprite or hidden)"
            )),
        }
    }

    fn unit_filter(&self) -> UnitFilter {
        if self.as_placed {
            UnitFilter::AsPlaced
        } else {
            UnitFilter::Melee
        }
    }
}

/// The JSON `MapLimitOptions` object: overrides of broodmap's default [`ResourceLimits`] for
/// parsing a map. Every field is optional.
#[derive(Debug, Default, serde::Deserialize)]
#[serde(rename_all = "camelCase", default, deny_unknown_fields)]
struct LimitOptions {
    max_map_bytes: Option<usize>,
    max_mpq_file_bytes: Option<usize>,
    max_chk_bytes: Option<usize>,
    max_chk_retained_bytes: Option<usize>,
    max_merged_chunk_bytes: Option<usize>,
}

impl LimitOptions {
    fn parse(json: Option<&str>) -> Result<LimitOptions, String> {
        match json.map(str::trim) {
            None | Some("") => Ok(LimitOptions::default()),
            Some(json) => serde_json::from_str(json).map_err(|e| format!("invalid options: {e}")),
        }
    }

    fn limits(&self) -> ResourceLimits {
        let mut limits = ResourceLimits::default();
        if let Some(bytes) = self.max_map_bytes {
            limits.max_map_bytes = bytes;
        }
        if let Some(bytes) = self.max_mpq_file_bytes {
            limits.max_mpq_file_bytes = bytes;
        }
        if let Some(bytes) = self.max_chk_bytes {
            limits.max_chk_bytes = bytes;
        }
        if let Some(bytes) = self.max_chk_retained_bytes {
            limits.max_chk_retained_bytes = bytes;
        }
        if let Some(bytes) = self.max_merged_chunk_bytes {
            limits.max_merged_chunk_bytes = bytes;
        }
        limits
    }
}

/// Parses a `.scm`/`.scx` map file within the limits `options` (`MapLimitOptions` JSON) sets.
fn parse_map(map_bytes: &[u8], options: Option<&str>) -> Result<Chk, String> {
    let limits = LimitOptions::parse(options)?.limits();
    let (chk, _mpq) = extract_chk_from_map_with_limits(map_bytes, None, None, &limits)
        .map_err(|e| format!("failed to parse map: {}", error_chain(&e)))?;
    Ok(chk)
}

/// An error's message followed by each of its sources', joined with `": "`. JS only receives the
/// string, so a top-level message like "Failed to read MPQ" would otherwise hide the cause (such as
/// which resource limit the file exceeded).
fn error_chain(error: &dyn std::error::Error) -> String {
    let mut message = error.to_string();
    let mut source = error.source();
    while let Some(cause) = source {
        let text = cause.to_string();
        // `#[error(transparent)]` wrappers repeat their source's message.
        if !message.ends_with(&text) {
            message.push_str(": ");
            message.push_str(&text);
        }
        source = cause.source();
    }
    message
}

fn parse_style(style: Option<&str>) -> Result<Option<ArtStyle>, String> {
    match style {
        None => Ok(None),
        Some("original") => Ok(Some(ArtStyle::Original)),
        Some("remastered") => Ok(Some(ArtStyle::Remastered)),
        Some("cartooned") | Some("carbot") => Ok(Some(ArtStyle::Cartooned)),
        Some(other) => Err(format!(
            "unknown style \"{other}\" (expected original, remastered or cartooned)"
        )),
    }
}

/// A rendered RGBA image, ready for `new ImageData(new Uint8ClampedArray(data), width, height)`.
#[wasm_bindgen]
pub struct RenderedImage {
    width: u32,
    height: u32,
    data: Vec<u8>,
    warnings: Vec<String>,
}

#[wasm_bindgen]
impl RenderedImage {
    #[wasm_bindgen(getter)]
    pub fn width(&self) -> u32 {
        self.width
    }

    #[wasm_bindgen(getter)]
    pub fn height(&self) -> u32 {
        self.height
    }

    /// The RGBA8 pixels, row-major (copies out of WASM memory).
    #[wasm_bindgen(getter)]
    pub fn data(&self) -> Vec<u8> {
        self.data.clone()
    }

    /// Non-fatal notes about things the render skipped.
    #[wasm_bindgen(getter)]
    pub fn warnings(&self) -> Vec<String> {
        self.warnings.clone()
    }
}

/// A parsed map plus the assets fed to it so far. See the module docs for the prefetch/render
/// flow.
#[wasm_bindgen]
pub struct MapRenderer {
    chk: Chk,
    source: MemorySource,
    /// Reverse lookup for [`MapRenderer::add_asset`]: every request this map has ever named
    /// (via `requiredAssets`/`requiredGraphics`), keyed by its CASC path.
    known: HashMap<String, AssetRequest>,
}

#[wasm_bindgen]
impl MapRenderer {
    /// Parses a `.scm`/`.scx` map file (MPQ + CHK). `options` is optional `MapLimitOptions` JSON
    /// overriding broodmap's default resource limits.
    #[wasm_bindgen(constructor)]
    pub fn new(map_bytes: &[u8], options: Option<String>) -> Result<MapRenderer, String> {
        Ok(MapRenderer {
            chk: parse_map(map_bytes, options.as_deref())?,
            source: MemorySource::new(),
            known: HashMap::new(),
        })
    }

    /// The map's scenario facts as a JSON `MapSummary`, like `summarizeMapJson`.
    #[wasm_bindgen(js_name = summaryJson)]
    pub fn summary_json(&self) -> Result<String, String> {
        summary::summary_json(&self.chk)
    }

    /// Map width in tiles (0 if the map has no readable terrain).
    #[wasm_bindgen(getter, js_name = widthTiles)]
    pub fn width_tiles(&self) -> u32 {
        self.chk.terrain().map(|t| t.width as u32).unwrap_or(0)
    }

    /// Map height in tiles (0 if the map has no readable terrain).
    #[wasm_bindgen(getter, js_name = heightTiles)]
    pub fn height_tiles(&self) -> u32 {
        self.chk.terrain().map(|t| t.height as u32).unwrap_or(0)
    }

    /// Round 1 of the prefetch: the CASC paths of the base assets (tileset tables + `.dat`
    /// tables) this map needs under `options`. Fetch and [`add_asset`](Self::add_asset) all of
    /// them before calling [`required_graphics`](Self::required_graphics).
    #[wasm_bindgen(js_name = requiredAssets)]
    pub fn required_assets(&mut self, options: &str) -> Result<Vec<String>, String> {
        let opts = JsOptions::parse(options)?.render_options()?;
        Ok(self.register(required_preview_assets_for_chk(&self.chk, &opts)))
    }

    /// Round 2 of the prefetch: the CASC paths of the art assets (anims, SD canvas GRPs) the
    /// map's units and sprites need under `options`. Requires round 1's tables to already be
    /// added. A path that fails to fetch can simply be skipped — that one drawable degrades,
    /// the render still succeeds.
    #[wasm_bindgen(js_name = requiredGraphics)]
    pub fn required_graphics(&mut self, options: &str) -> Result<Vec<String>, String> {
        let opts = JsOptions::parse(options)?.render_options()?;
        let data = GameData::load(&self.source)
            .map_err(|e| format!("game data tables not loaded (add requiredAssets first): {e}"))?;
        Ok(self.register(required_preview_graphics_for_chk(&self.chk, &data, &opts)))
    }

    /// Feeds one fetched asset back in, keyed by the CASC path `requiredAssets`/
    /// `requiredGraphics` returned. Unknown paths are an error (they'd silently never be read).
    #[wasm_bindgen(js_name = addAsset)]
    pub fn add_asset(&mut self, casc_path: &str, bytes: Vec<u8>) -> Result<(), String> {
        let request = self.known.get(casc_path).ok_or_else(|| {
            format!(
                "unknown asset path \"{casc_path}\" (not named by requiredAssets/requiredGraphics)"
            )
        })?;
        self.source.insert(request.clone(), bytes);
        Ok(())
    }

    /// Loads every asset a render under `options` needs straight from `storage`, in place of
    /// the `requiredAssets`/`requiredGraphics`/`addAsset` prefetch. Returns the CASC paths of
    /// art assets the install doesn't have: those drawables degrade and the render still
    /// succeeds. Throws if a base asset (tileset or `.dat` table) is missing or any read fails.
    ///
    /// With a `region` in `options`, only that region's art is loaded; leave it out to load
    /// what every region of the map needs.
    #[wasm_bindgen(js_name = loadAssets)]
    pub fn load_assets(
        &mut self,
        storage: &CascStorage,
        options: &str,
    ) -> Result<Vec<String>, String> {
        let opts = JsOptions::parse(options)?.render_options()?;
        self.load_assets_with(&opts, |req| storage.read(req))
    }

    /// Renders the map preview to RGBA pixels: the whole map, or with `region` set, that
    /// rectangle of tiles of it (exactly the matching crop of the whole-map render, so regions
    /// tile seamlessly). A region hanging off the map is clipped to it, so the image can be
    /// smaller than `region` at the map's edges; one entirely outside the map is 0x0.
    #[wasm_bindgen(js_name = renderRgba)]
    pub fn render_rgba(&self, options: &str) -> Result<RenderedImage, String> {
        let js_opts = JsOptions::parse(options)?;
        let opts = js_opts.render_options()?;
        if js_opts.terrain_only {
            let terrain = self
                .chk
                .terrain()
                .map_err(|e| format!("map has no readable terrain: {e}"))?;
            let image = render_terrain(terrain, self.chk.tileset(), &self.source, &opts)
                .map_err(|e| format!("render failed: {e}"))?;
            return Ok(RenderedImage {
                width: image.width,
                height: image.height,
                data: image.data,
                warnings: Vec::new(),
            });
        }
        let preview = render_chk_preview(&self.chk, &self.source, &opts)
            .map_err(|e| format!("render failed: {e}"))?;
        Ok(RenderedImage {
            width: preview.image.width,
            height: preview.image.height,
            data: preview.image.data,
            warnings: preview.warnings,
        })
    }

    /// Renders the map preview and encodes it as a PNG.
    #[wasm_bindgen(js_name = renderPng)]
    pub fn render_png(&self, options: &str) -> Result<Vec<u8>, String> {
        let image = self.render_rgba(options)?;
        broodmap_render::RgbaImage {
            width: image.width,
            height: image.height,
            data: image.data,
        }
        .encode_png()
        .map_err(|e| format!("PNG encoding failed: {e}"))
    }

    /// Renders the zero-asset minimap to RGBA pixels. Needs no assets at all; if round 1's
    /// `.dat` tables happen to be loaded they refine dot sizing and melee filtering.
    #[wasm_bindgen(js_name = minimapRgba)]
    pub fn minimap_rgba(&self, options: &str) -> Result<RenderedImage, String> {
        let opts = JsOptions::parse(options)?.minimap_options()?;
        let data = GameData::load(&self.source).ok();
        let preview = render_chk_minimap(&self.chk, data.as_ref(), &opts);
        Ok(RenderedImage {
            width: preview.image.width,
            height: preview.image.height,
            data: preview.image.data,
            warnings: preview.warnings,
        })
    }

    /// Renders the zero-asset minimap and encodes it as a PNG.
    #[wasm_bindgen(js_name = minimapPng)]
    pub fn minimap_png(&self, options: &str) -> Result<Vec<u8>, String> {
        let image = self.minimap_rgba(options)?;
        broodmap_render::RgbaImage {
            width: image.width,
            height: image.height,
            data: image.data,
        }
        .encode_png()
        .map_err(|e| format!("PNG encoding failed: {e}"))
    }

    /// Builds the render plan (the decide/draw split — see `broodmap-render`'s `plan` module)
    /// as JSON, for external executors like a GPU renderer. Requires round 1's assets.
    #[wasm_bindgen(js_name = planJson)]
    pub fn plan_json(&self, options: &str) -> Result<String, String> {
        let opts = JsOptions::parse(options)?.render_options()?;
        let plan = plan_chk_preview(&self.chk, &self.source, &opts)
            .map_err(|e| format!("planning failed: {e}"))?;
        serde_json::to_string(&plan).map_err(|e| format!("plan serialization: {e}"))
    }
}

impl MapRenderer {
    /// Registers requests in the path -> request lookup and returns their CASC paths.
    fn register(&mut self, requests: Vec<AssetRequest>) -> Vec<String> {
        requests
            .into_iter()
            .map(|request| {
                let path = request.casc_path();
                self.known.insert(path.clone(), request);
                path
            })
            .collect()
    }

    /// Both prefetch rounds against a synchronous reader. See [`MapRenderer::load_assets`].
    fn load_assets_with(
        &mut self,
        opts: &RenderOptions,
        mut read: impl FnMut(&AssetRequest) -> Result<Arc<[u8]>, ReadFailure>,
    ) -> Result<Vec<String>, String> {
        for request in required_preview_assets_for_chk(&self.chk, opts) {
            match read(&request) {
                Ok(bytes) => {
                    self.source.insert(request, bytes);
                }
                Err(ReadFailure::Missing) => {
                    return Err(format!("base asset \"{}\" is missing", request.casc_path()));
                }
                Err(ReadFailure::Error(e)) => {
                    return Err(format!("failed to read \"{}\": {e}", request.casc_path()));
                }
            }
        }
        let graphics = {
            let data = GameData::load(&self.source)
                .map_err(|e| format!("failed to load game data tables: {e}"))?;
            required_preview_graphics_for_chk(&self.chk, &data, opts)
        };
        let mut missing = Vec::new();
        for request in graphics {
            match read(&request) {
                Ok(bytes) => {
                    self.source.insert(request, bytes);
                }
                Err(ReadFailure::Missing) => missing.push(request.casc_path()),
                Err(ReadFailure::Error(e)) => {
                    return Err(format!("failed to read \"{}\": {e}", request.casc_path()));
                }
            }
        }
        Ok(missing)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn options_parse_defaults_and_rejects_unknown_fields() {
        let opts = JsOptions::parse("").unwrap();
        let render = opts.render_options().unwrap();
        assert_eq!(render.art_style, ArtStyle::Original);
        assert_eq!(render.max_dimension, Some(1024));
        assert_eq!(render.unit_filter, UnitFilter::Melee);

        let opts =
            JsOptions::parse(r#"{"style":"cartooned","size":512,"asPlaced":true,"scale":4}"#)
                .unwrap();
        assert_eq!(
            opts.render_options().unwrap().art_style,
            ArtStyle::Cartooned
        );
        assert_eq!(opts.render_options().unwrap().max_dimension, Some(512));
        assert_eq!(
            opts.render_options().unwrap().unit_filter,
            UnitFilter::AsPlaced
        );
        assert_eq!(opts.minimap_options().unwrap().scale, 4);

        let opts = JsOptions::parse(
            r#"{"region":{"x":16,"y":32,"width":16,"height":8},"maxOutputPixels":1024}"#,
        )
        .unwrap()
        .render_options()
        .unwrap();
        assert_eq!(
            opts.region,
            Some(TileRect {
                x: 16,
                y: 32,
                width: 16,
                height: 8
            })
        );
        assert_eq!(opts.max_output_pixels, 1024);
        assert_eq!(
            JsOptions::parse("")
                .unwrap()
                .render_options()
                .unwrap()
                .region,
            None
        );
        assert!(JsOptions::parse(r#"{"region":{"x":0,"y":0,"width":1}}"#).is_err());
        assert!(
            JsOptions::parse(r#"{"region":{"x":0,"y":0,"width":1,"height":1,"z":0}}"#).is_err()
        );
        assert!(JsOptions::parse(r#"{"region":{"x":-1,"y":0,"width":1,"height":1}}"#).is_err());

        assert!(JsOptions::parse(r#"{"styel":"original"}"#).is_err());
        assert!(
            JsOptions::parse(r#"{"style":"hd"}"#)
                .unwrap()
                .render_options()
                .is_err()
        );
    }

    #[test]
    fn map_renderer_round_trips_a_real_map_bundleless() {
        // The zero-asset minimap needs nothing fetched at all, so it exercises parse +
        // rendering end to end without any asset fixtures.
        let map_bytes = include_bytes!("../../broodmap/assets/lt.scm");
        let map = MapRenderer::new(map_bytes, None).unwrap();
        assert_eq!((map.width_tiles(), map.height_tiles()), (128, 128));

        let minimap = map.minimap_rgba(r#"{"scale":2}"#).unwrap();
        assert_eq!((minimap.width, minimap.height), (256, 256));
        assert_eq!(minimap.data.len(), 256 * 256 * 4);
    }

    #[test]
    fn add_asset_rejects_paths_the_map_never_asked_for() {
        let map_bytes = include_bytes!("../../broodmap/assets/lt.scm");
        let mut map = MapRenderer::new(map_bytes, None).unwrap();
        assert!(map.add_asset("TileSet/jungle.cv5", vec![0]).is_err());

        let paths = map.required_assets("").unwrap();
        assert!(paths.contains(&"TileSet/jungle.cv5".to_string()));
        assert!(map.add_asset("TileSet/jungle.cv5", vec![0]).is_ok());
    }

    #[test]
    fn load_assets_fails_on_a_missing_or_unreadable_base_asset() {
        let map_bytes = include_bytes!("../../broodmap/assets/lt.scm");
        let opts = RenderOptions::default();

        let mut map = MapRenderer::new(map_bytes, None).unwrap();
        let err = map
            .load_assets_with(&opts, |_| Err(ReadFailure::Missing))
            .unwrap_err();
        assert!(err.contains("is missing"), "{err}");

        let mut map = MapRenderer::new(map_bytes, None).unwrap();
        let err = map
            .load_assets_with(&opts, |_| Err(ReadFailure::Error("disk on fire".into())))
            .unwrap_err();
        assert!(err.contains("disk on fire"), "{err}");
    }

    /// `loadAssets` must render exactly what the two-round prefetch renders from the same
    /// install. Needs a real SC:R install, like broodmap-render's real-asset tests.
    #[test]
    fn load_assets_matches_the_prefetch_flow() {
        use broodmap_render::{CascSource, SourceError, TilesetDataSource};

        let Some(dir) = std::env::var_os("BROODMAP_TEST_SCR_DIR") else {
            eprintln!("skipping: BROODMAP_TEST_SCR_DIR not set");
            return;
        };
        let source = CascSource::open(dir).expect("BROODMAP_TEST_SCR_DIR should be a SC:R install");
        let map_bytes = include_bytes!("../../broodmap/assets/lt.scm");
        let options = r#"{"style":"original","size":512,"startLocations":"hidden"}"#;
        let opts = JsOptions::parse(options).unwrap().render_options().unwrap();

        let mut loaded = MapRenderer::new(map_bytes, None).unwrap();
        let missing = loaded
            .load_assets_with(&opts, |req| {
                source.read(req).map_err(|e| match e {
                    SourceError::NotFound => ReadFailure::Missing,
                    e => ReadFailure::Error(e.to_string()),
                })
            })
            .unwrap();
        assert!(missing.is_empty(), "{missing:?}");

        let mut prefetched = MapRenderer::new(map_bytes, None).unwrap();
        let add_all = |map: &mut MapRenderer, paths: Vec<String>| {
            for path in paths {
                let request = map.known[&path].clone();
                map.add_asset(&path, source.read(&request).unwrap().to_vec())
                    .unwrap();
            }
        };
        let paths = prefetched.required_assets(options).unwrap();
        add_all(&mut prefetched, paths);
        let paths = prefetched.required_graphics(options).unwrap();
        add_all(&mut prefetched, paths);

        assert_eq!(
            loaded.render_png(options).unwrap(),
            prefetched.render_png(options).unwrap()
        );
    }

    #[test]
    fn parse_errors_name_the_exceeded_limit() {
        let error = MapRenderer::new(
            include_bytes!("../../broodmap/assets/lt.scm"),
            Some(r#"{"maxChkBytes":16}"#.into()),
        )
        .err()
        .unwrap();
        assert!(
            error.starts_with("failed to parse map: Failed to read MPQ: CHK bytes limit exceeded"),
            "{error}"
        );
    }

    /// `renderRgba` with a `region` returns exactly that rectangle of the whole-map render, after
    /// `loadAssets` without a region loaded what every region needs. Needs a real SC:R install.
    #[test]
    fn region_render_is_a_crop_of_the_whole_render() {
        use broodmap_render::{CascSource, SourceError, TilesetDataSource};

        let Some(dir) = std::env::var_os("BROODMAP_TEST_SCR_DIR") else {
            eprintln!("skipping: BROODMAP_TEST_SCR_DIR not set");
            return;
        };
        let source = CascSource::open(dir).expect("BROODMAP_TEST_SCR_DIR should be a SC:R install");
        let map_bytes = include_bytes!("../../broodmap/assets/lt.scm");
        // 16 px/tile on the 128x128 Lost Temple: a 2:1 downscale of the SD art.
        let whole_options = r#"{"style":"original","size":2048}"#;
        let opts = JsOptions::parse(whole_options)
            .unwrap()
            .render_options()
            .unwrap();

        let mut map = MapRenderer::new(map_bytes, None).unwrap();
        let missing = map
            .load_assets_with(&opts, |req| {
                source.read(req).map_err(|e| match e {
                    SourceError::NotFound => ReadFailure::Missing,
                    e => ReadFailure::Error(e.to_string()),
                })
            })
            .unwrap();
        assert!(missing.is_empty(), "{missing:?}");

        let whole = map.render_rgba(whole_options).unwrap();
        assert_eq!((whole.width, whole.height), (2048, 2048));
        for (x, y, width, height) in [(0, 0, 32, 32), (48, 80, 32, 32), (120, 100, 32, 32)] {
            let region = map
                .render_rgba(&format!(
                    r#"{{"style":"original","size":2048,"region":{{"x":{x},"y":{y},"width":{width},"height":{height}}}}}"#
                ))
                .unwrap();
            let (w, h) = ((width.min(128 - x)) * 16, (height.min(128 - y)) * 16);
            assert_eq!((region.width, region.height), (w, h));
            for row in 0..h {
                let src = (((y * 16 + row) * 2048 + x * 16) * 4) as usize;
                let dst = (row * w * 4) as usize;
                assert!(
                    region.data[dst..dst + w as usize * 4] == whole.data[src..src + w as usize * 4],
                    "region ({x}, {y}) row {row} differs"
                );
            }
        }
    }
}
