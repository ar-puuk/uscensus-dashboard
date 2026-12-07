# Changelog

Notable changes to Zone Data Studio. The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and
versions follow [Semantic Versioning](https://semver.org/). No version has been tagged yet; 0.1.0 is the version in
`package.json`.

## [Unreleased]

### Added

- **One scrollbar style everywhere:** thin and quiet, in every panel, list, menu and text box, in both themes.
- **SQL syntax colouring in the Query editor** (keywords, functions, numbers, strings, field names, in both themes),
  also on the one-line SQL preview under the builder. Status messages carry an icon.
- **One dropdown for the whole app.** Every selection list now uses the same component, so the closed control, the open
  list, the focus ring and keyboard use (arrows, Home/End, type to jump, Esc) look and behave the same in every browser
  and theme. The list opens upward when there is no room below.
- **Automatic errors and select-by-attributes on the Review step.** Only values that cannot be true are flagged
  automatically (households without people or the reverse, fewer than one person per household, negative counts,
  parts that do not add up, households above units). Everything else is the user's to define in the **Query** editor:
  one **Query** with the builder and its SQL side by side, kept in sync both ways: a row builder (field, optional rate, comparison, value or field) and
  the SQL it writes, editable, with field list, operators and unique values. Verify counts the matching zones; Apply
  selects them and the map fades every other zone. Queries can be saved and are written into the recipe and `methods.md`.
- **Beta gate in `docs/PIPELINE.md`**: the site stays unpublished until a stated checklist is met; the Pages deploy
  (step 0) moves to just before the LODES step and starts as a labelled, noindexed preview.
- **Build plan in `docs/PIPELINE.md`**: twelve steps (0 to 11) from deploying the site to forecasting, each with files,
  data route, tests, a numeric done-when and what is still to verify.
- **`docs/VISION.md`**: the target state for the app as a TAZ data desk for small MPOs, checked against ActivitySim,
  PopulationSim, the LODES8 and Smart Location Database documents and a state DOT guide, with live CORS tests of each
  source and a staged roadmap.
- **Years and releases from the Census API's own catalog.** Target years run from 2010 to the latest ACS 5-year
  release with block groups. Which releases exist, and whether each ACS release reaches block groups, is read from
  `api.census.gov/data.json` and each release's `geography.json` (no key, refreshed daily).
- **A census setting** for blocks, block weights and Decennial counts. It defaults to the last census before the
  target year (2010 SF1 for 2013–2019, 2020 DHC from 2020) and can be switched. When the blocks come from a different
  census than the ACS release's geography (2020 blocks for ACS 2017, say), each block is placed in the ACS block group
  that holds its internal point, with no relationship file.
- **2010 census support**: 2010 SF1 block counts, 2010 TIGERweb blocks and block groups, and the vintage 2019
  Population Estimates series for 2011–2019.
- **ACS for population and housing outside census years.** Population, group quarters, households, housing units and
  households by size come from the target year's ACS (B01003, B25008, B25003, B25001, B25009), split to blocks by the
  census's counts. Census counts are exact only in the census year.
- **Weight fallback.** Where a block group has none of a weight in the census (ACS group quarters where the census
  counted none), it is split by the next weight it has; the run notes report how much.
- **Tables read at the level the API publishes them.** A table that comes back empty at block group (ACS) or block
  (census) is read again by tract, then by county, and split to blocks by the census's weights. ACS 2010–2012, which has
  no block groups on the API, is read by tract.
- **Availability flags** on the Variables step: "tract only", "county only", "not in ACS 2022", "state only" and
  "no 2015 version", from table metadata and a probe in one county of the zones.
- **Variable versions by source and year.** A variable can name a table for the 2010 census, the 2020 census, every ACS
  release, or a range of ACS releases; all versions write the same columns. The builder edits each version and shows
  which one every target year reads.
- **Census-year source.** In census years, variables with both census and ACS versions read census counts by default;
  a switch on Year & sources, or a variable's own setting in the builder, reads ACS instead.
- The builder can build from 2010 SF1 tables.
- More NCES college years (2015–16 to 2025–26).
- `e2e/real-census.mjs`: every census-year path and the table-level fallbacks against the real Census API, with a key
  from `CENSUS_API_KEY` (never printed).
- `start-dev.bat` and `stop-dev.bat` for the dev server on port 5199.
- [`docs/PIPELINE.md`](docs/PIPELINE.md): how a run turns Census data into zone values, step by step.
- The Export step shows R and Python script exports as planned options (see "Not built yet" in `docs/PIPELINE.md`).

### Changed

- The Year & sources step has one Decennial row, hatched cells for releases published only by tract, grayed planned
  sources, and sections for the census and the census-year source.
- Decennial definitions are stored as dataset `dec` with a `census`; definitions saved as `dec2020` are migrated.
- Tables missing from a year's release are skipped with a note instead of failing the run.

### Fixed

- ACS tables published only by tract (B17001, B08201 and others) were read as zeros by block group. B08201 is behind
  the built-in "Households by vehicles", which was zero in every year.
- Census tables published only by tract (PCT tables) were read as zeros by block.
- "Existing object blocks is of type Table" on the Zones step after an app update.
- A Census answer with no rows was cached and could be reused by later requests.
- The dev server's missing source map warning for the DuckDB worker.

## [0.1.0] - 2026-12-03

The first version of the web app: a static rebuild of the earlier R Shiny census explorer.

### Added

- Upload TAZ, MAZ or any polygon layer (Shapefile, GeoPackage, GeoJSON, FlatGeobuf, GeoParquet, KML), with checks for
  the coordinate system, unique ids, invalid geometry and overlaps.
- ACS 5-year, Decennial, Population Estimates and NCES data allocated to zones in the browser with DuckDB-WASM:
  block-weighted or area-weighted, with margins of error, shares, derived columns, integerizing and Population Estimates
  scaling.
- A variable builder for any ACS or Decennial table: combine, keep, breakpoints, pick or manual groups; drag lines
  between columns; added columns; a live preview computed like a run.
- Review: a map of every column, a zone table, control totals, parts-add-up checks and a SQL console.
- Export to GeoPackage, Shapefile, GeoParquet, FlatGeobuf, GeoJSON, KML, CSV or Excel, with a data dictionary, a
  methods note and a recipe.
- Dark and light themes, Lucide icons, a command palette, a memory meter, and the design canvas boards.
- Unit tests and Playwright scripts.

### Removed

- The R Shiny app (`app.R`). It is still on `main`.

## Shiny app - 2024-05

The original R Shiny census explorer (`app.R`).

[Unreleased]: https://github.com/ar-puuk/uscensus-dashboard/compare/2f5b4ea...dev
[0.1.0]: https://github.com/ar-puuk/uscensus-dashboard/compare/a6b522e...2f5b4ea
