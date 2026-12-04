# Decisions

Short records of choices that are not obvious from the code.

## DuckDB-WASM 1.33.1-dev128.0 (DuckDB 2.0.1), a pre-release

The 1.5.x line could not load the spatial extension's GDAL writers at all. The pinned dev build can. Extensions
(spatial, parquet, json) are self-hosted under `public/duckdb-ext/v2.0.1/wasm_eh/` by `scripts/fetch-duckdb-ext.mjs`,
so the app does not depend on extensions.duckdb.org at run time. Spatial is about 23.5 MB; it is fetched once and
cached by the browser.

## GDAL is used to read zones, not to write results

In this build `COPY … TO … (FORMAT GDAL)` returns success but damages any file whose driver seeks back to patch a
header: Shapefile `.shp`/`.shx` headers keep their initial values, FlatGeobuf headers are broken, GeoPackage fails,
and even GeoJSON gets a stray first byte. Files written in one sequential pass (`.prj`, `.cpg`) are fine, and
DuckDB's own Parquet and CSV writers are fine.

So exports are written as follows (`src/lib/export.ts`, `src/lib/writers.ts`):

| Format | Writer |
|---|---|
| GeoParquet, CSV | DuckDB `COPY` (CRS stored in GeoParquet metadata via `ST_SetCRS`) |
| Shapefile | `writers.ts` (shp/shx/dbf), `.cpg` = UTF-8, `.prj` = the uploaded one, else made by GDAL |
| GeoPackage | sql.js (SQLite in WASM, loaded only for this format) plus GeoPackage geometry headers |
| FlatGeobuf | the `flatgeobuf` package (EPSG codes only) |
| GeoJSON, KML | `writers.ts`, always WGS 84 |

Every format is checked by `e2e/export.mjs` and read back with GDAL (pyogrio) and pyarrow. Revisit when a newer
DuckDB-WASM fixes the GDAL virtual file system.

## Data is fetched live, not hosted

Census API, TIGERweb and NCES ArcGIS services all allow browser requests. Responses are cached in Cache Storage
(`zds-v1`) without the API key. LEHD (LODES) and www2.census.gov downloads do not allow browser requests and would
need a relay; LEHD is on hold.

## Counties are chosen by overlap

Counties come from TIGERweb by the zones' convex hull, then any county holding under 0.2% of the zone area (edge
slivers of generalized outlines) is dropped before whole-county blocks are read.

## Allocation, margins of error and scaling (added with the canvas features)

- **Allocation.** Block-weighted (default) splits each ACS block group to its 2020 blocks by the variable's weight; area-weighted
  intersects zones with TIGERweb block-group outlines (layer 8, generalized to ~10 m) and splits by area share. Geometry is snapped
  to a 1e-6° grid before intersecting, because generalized outlines otherwise raise GEOS "non-noded intersection" errors.
  Both paths produce a `zb (_zid, bg, s_<weight>)` table, so ACS sums, MOEs and checks share one code path. Dasymetric is shown
  but not built.
- **Margins of error** are approximated per zone as sqrt(Σ (share × MOE_bg)²), with MOE_bg = sqrt(Σ line MOE²) (ACS handbook,
  formula 1). Covariance is ignored; methods.md says so.
- **Shares** are zone sums divided by zone sums of the table total (line _001), never averaged rates.
- **Integerize** is bucket rounding over all zones: it keeps each column's regional total, not per-county totals.
- **Population Estimates** scale Decennial and block counts by county growth from April 2020 to July of the target year,
  from `/pep/charv` (newest vintage first, largest row per county/year/month = the total). Opt-in; needs a key.
- **Overlaps** are pairs whose intersection exceeds 1% of the smaller zone. Generalized boundary files (like the sample tracts)
  have hundreds of thin edge slivers that are not real overlaps.
- **Testing without a key.** `e2e/engine.mjs` answers api.census.gov data calls with synthetic, internally consistent numbers via
  Playwright routing, while TIGERweb and NCES stay live. It checks parts, shares, MOEs, derived columns, PEP, both
  allocations, integerizing and the XLSX/roll-up export. The real Census responses for ACS, Decennial and PEP are still unverified.
