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

## Years and geography follow the Census API's own metadata

Which releases exist is read from the API catalog (`api.census.gov/data.json`, no key, refreshed daily and kept in
localStorage) and each ACS release's `geography.json` (whether it reaches block groups; cached for good). The target
year runs from the first census with blocks (2010) to the latest ACS 5-year release with block groups. Built-in
defaults cover the time before the catalog answers.

- **ACS geography is the decade's census geography.** Releases up to 2019 are on 2010 block groups, 2020 on are on 2020
  block groups. ACS 2009–2012 is on the API by tract only (2009 is on 2000 geography and is not used).
- **Every table is read at the finest level the API has values for it, then split to blocks.** A request at a level
  a table is not published at returns rows of nulls (ACS B17001, B08201 by block group; census PCT tables by block).
  Those columns are detected and the table is read again one level up: block group (ACS) or block (census), then
  tract, then county. In 2010–2012 every ACS table starts at tract (the matrix hatches those years). Estimates read
  above the block are split to blocks by the census's weights over their unit (`left(bg, 11)` for tracts, `left(bg, 5)`
  for counties) and summed to zones, census counts included; area weighting (ACS only) uses the union of the unit's
  block-group outlines. Tables published only for states (ACS B16001 in 2022) are skipped with a note.
- **Tables a release does not have are skipped**, found from its table metadata (`groups/<table>.json`, no key; B24010
  is not in ACS 2022), instead of failing the run.
- **The Variables step flags all of this before a run** (`availability()`): for each chosen Census variable it finds the
  release the year uses, checks the table's lines in that release's metadata, and probes the finest level with values
  in one county of the zones (one tract for blocks). "tract only" and "county only" rows are split from there;
  "not in ACS 2022", "state only" and "not in 2010 codes" rows are skipped. Probes are cached like any response.
- **The census is a setting, defaulting to the last census before the year.** It decides the blocks that place data in
  zones, the population, household (2010 SF1 H13, 2020 DHC H9) and housing-unit weights, and the Decennial counts.
  TIGERweb serves 2010 blocks (`tigerWMS_Census2010` layer 18, block groups 16) and 2020 blocks (layer 10, 8).
- **Mixing a census with another decade's ACS** (2020 blocks for ACS 2017, say) needs no block relationship file: each
  block's internal point is placed in the ACS geography's block-group outline (`blocks_<census>_in_<decade>`), and the
  block-group estimate is split over the blocks found inside it. Block groups with no block point inside are reported
  as unallocated.
- **Census counts are exact only in the census year.** In any other year, population, group quarters, households,
  housing units and households by size come from that year's ACS block groups (B01003, B25008, B25003, B25001, B25009),
  split to blocks by the census's population, group-quarters population, households or housing units, and summed to
  zones. Group-quarters population is total population less the population in occupied units (B26001 is not
  published by block group). Census counts are used as they are only in the census year itself.
- **Weights fall back** where a block group has none of a weight in the census (ACS group quarters where the census
  counted none, households in a block group or tract that was empty): group quarters → population → housing units,
  households → housing units → population. The amount split that way is reported in the run notes.
- **A variable has versions by source and year** (`src/lib/versions.ts`). Tables are added, split and renumbered over
  time, so a variable can name a table for each census and for each span of ACS releases: its own table is the first
  version and sets the output names; the others (`versions`) write the same columns, matched by position. A run reads,
  for its year: the census's version in a census year (unless ACS is chosen there: for every variable on Year &
  sources, `RunOptions.censusYear`, or for one variable in the builder, `inCensusYear`, which wins); else the ACS version whose range covers the year's release,
  else the all-years ACS version; else the census's version (its counts as of the census); else nothing, and the
  variable is skipped with a note and flagged on the Variables step ("no 2015 version"). The catalog's forms
  (`byCensus` in the other census's codes, `acsYears` for the ACS version of a census count) are read as versions, so
  curated rows open in the builder with all their versions. The builder edits one version at a time, adds and removes
  versions, sets an ACS version's releases, and shows a strip of target years coloured by the version each reads.
  2010 SF1 tables (`H013002` line codes) can be built from like ACS and DHC tables.
- **Empty answers are not cached.** A Census table with a header and no rows is not kept in the response cache (the
  API answers "no data" with 204), so a passing gap cannot stick to a URL.
  A builder variable keeps the census it was read from; a run on the other census skips it with a note.
- **Population Estimates** now matter only for census counts used in another year (keyless TIGERweb counts, tables
  built from the census, 2011–2012). They **only scale forward**, within the census's own series: vintage 2019 `pep/population` for 2010
  (DATE_CODE 1 = census, 3 + k = July 2010 + k), `pep/charv` vintages for 2020. A 2020 census used for a 2017 target is
  not scaled back.

## Schools come from NCES's own map server

`nces.ed.gov/opengis` has enrollment and teachers (EDGE_ADMINDATA_PUBLICSCH) from 2017–18, public school and college
locations from 2015–16, and private schools every other year from 2015–16. Older CCD years exist only as files or
third-party APIs (Urban Institute, IPUMS/NHGIS), which the app does not depend on. For earlier targets the first
available year is used and the run says so.

## Counties are chosen by overlap

Counties come from TIGERweb by the zones' convex hull, then any county holding under 0.2% of the zone area (edge
slivers of generalized outlines) is dropped before whole-county blocks are read.

## Allocation, margins of error and scaling (added with the canvas features)

- **Allocation.** Block-weighted (default) splits each ACS block group to the chosen census's blocks by the variable's weight; area-weighted
  intersects zones with TIGERweb block-group outlines of the ACS release's geography (generalized to ~10 m) and splits by area share. Geometry is snapped
  to a 1e-6° grid before intersecting, because generalized outlines otherwise raise GEOS "non-noded intersection" errors.
  Both paths produce a `zb (_zid, bg, s_<weight>)` table, so ACS sums, MOEs and checks share one code path. Dasymetric is shown
  but not built.
- **Margins of error** are approximated per zone as sqrt(Σ (share × MOE_bg)²), with MOE_bg = sqrt(Σ line MOE²) (ACS handbook,
  formula 1). Covariance is ignored; methods.md says so.
- **Shares** are zone sums divided by zone sums of the table total (line _001), never averaged rates.
- **Integerize** is bucket rounding over all zones: it keeps each column's regional total, not per-county totals.
- **Population Estimates** scale Decennial and block counts by county growth from the census (April 1) to July of the target
  year (see above; in `charv`, the largest row per county/year/month is the total). Opt-in; needs a key.
- **Overlaps** are pairs whose intersection exceeds 1% of the smaller zone. Generalized boundary files (like the sample tracts)
  have hundreds of thin edge slivers that are not real overlaps.
- **Testing without a key.** `e2e/engine.mjs` answers api.census.gov data calls with synthetic, internally consistent numbers via
  Playwright routing, while TIGERweb and NCES stay live. It checks parts, shares, MOEs, derived columns, PEP, both
  allocations, integerizing, 2017 runs on 2010 blocks and on 2020 blocks placed in 2010 block groups, a tract-only table,
  2011 by tract, a tract-only census table, a county-only ACS table, a table missing from the release, the
  availability flags, and the XLSX/roll-up export. `e2e/real-census.mjs` runs the same paths against the real API with
  `CENSUS_API_KEY` from `.env` (`node --env-file=.env e2e/real-census.mjs`; the key is never printed).
