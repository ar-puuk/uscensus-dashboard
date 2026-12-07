# Zone Data Studio

Put U.S. Census data on your own zones, in the browser. Upload a TAZ, MAZ or any other polygon layer, pick a year and
the variables you need, and download a GIS-ready file with the Census numbers allocated to every zone, plus a data
dictionary, a methods note and a recipe that reproduces the run.

Everything runs on your machine. The zones never leave the browser: Census, TIGERweb and NCES data are fetched live
and joined locally with [DuckDB-WASM](https://duckdb.org/docs/api/wasm/overview) and its spatial extension. There is
no server to deploy, only static files.

## What it does

1. **Zones.** Read a Shapefile (zipped or its loose files), GeoPackage, GeoJSON, FlatGeobuf, GeoParquet or KML. The layer is checked for its coordinate
   system, unique IDs, invalid geometry (repaired) and overlaps, and matched to the Census blocks it covers.
2. **Year and sources.** Pick a target year from 2010 on; the years and releases on offer come from the Census API's
   own catalog. Each source (ACS 5-year, Decennial 2010 or 2020, Population Estimates, NCES public and private schools,
   IPEDS) uses that year or its nearest earlier release. Blocks and Decennial counts come from the last census before
   the year (2010 for 2013–2019) unless you pick the other one; ACS releases up to 2019 are on 2010 block groups and
   later ones on 2020 block groups, and blocks from the other census are placed in them by internal point. In census
   years, variables with both read the census counts by default, or ACS estimates if you choose (per variable too). Tables the
   API publishes only by tract or county (and every ACS table in 2010–2012) are read there and split the same way. Choose how ACS block-group
   estimates are split to zones: by block weights (population, households, housing units) or by area.
3. **Variables.** Pick from a catalog grouped by topic (population and housing, household segments, employment,
   education, equity), or build your own from any ACS or Decennial table. The builder reads a table's dimensions from
   its labels, so you can combine, keep, split by breakpoints or regroup lines by dragging them between columns.
   A variable can have a version for each source and span of years (the 2010 census, the 2020 census, ACS for every
   release or for some releases), all writing the same columns; each run reads the one for its year. Chosen
   variables are flagged when the year's release publishes them only by tract or county, or has no version for it.
4. **Review.** A choropleth of every column, a sortable zone table, a SQL console on the results, control totals
   against the source, and checks that the parts add up.
5. **Export.** GeoPackage, Shapefile, GeoParquet, FlatGeobuf, GeoJSON, KML, or a table only (CSV or Excel), in the
   zones' own coordinate system or another one. The bundle includes `data_dictionary.csv`, `methods.md` and
   `recipe.json`.

A [Census API key](https://api.census.gov/data/key_signup.html) is needed for ACS, Decennial and Population Estimates
tables. It is sent only to api.census.gov and, if you ask, remembered in this browser. Without a key, census block counts
and the school layers still work. Try it without any data of your own with **Try sample zones** (Salt Lake County
census tracts).

## Getting started

Needs [Node.js](https://nodejs.org/) 20.19+ or 22.12+.

```sh
npm install
npm run dev        # http://localhost:5199
```

On Windows, double-click `start-dev.bat` instead: it installs dependencies if needed, starts the server and opens the
browser. `stop-dev.bat` stops it.

The first `dev` or `build` downloads the DuckDB extensions (spatial, parquet, json) into `public/duckdb-ext/`, so the
app never contacts extensions.duckdb.org at run time.

| Command | What it does |
|---|---|
| `npm run dev` | Development server |
| `npm run build` | Production build in `dist/` (relative paths, so it works from any folder, e.g. GitHub Pages) |
| `npm run preview` | Serve the production build on port 5198 |
| `npm run check` | Type-check the Svelte and TypeScript code |
| `npm test` | Unit tests (Vitest) |
| `npm run e2e` | Click through the whole app with the sample zones (needs `npm run dev` running) |

## Tests

Unit tests cover the variable builder and the file writers. The scripts in `e2e/` drive the app in Chromium with
[Playwright](https://playwright.dev/) against the dev server (`npm run dev`, port 5199):

- `ui-smoke.mjs` walks every step and downloads a bundle; `THEME=light` for the light theme.
- `engine.mjs` checks the numbers end to end (parts, shares, margins of error, both allocations, Population Estimates,
  previews against full runs). It answers Census API calls with synthetic data, so no key is needed.
- `builder.mjs` covers the custom-variable builder, including drag and drop.
- `export.mjs` writes every format and reads it back.
- `basemap.mjs` checks that switching basemap or theme never drops the zones from the map.
- `real-census.mjs` runs every census-year path against the real Census API. It needs a key in `CENSUS_API_KEY`, for
  example in a `.env` file (git ignores it): `node --env-file=.env e2e/real-census.mjs`.

## How it is built

[Svelte 5](https://svelte.dev/) and TypeScript with [Vite](https://vite.dev/), [MapLibre GL JS](https://maplibre.org/)
with [OpenFreeMap](https://openfreemap.org/) basemaps, [DuckDB-WASM](https://duckdb.org/) for every spatial join and
aggregation, and [Lucide](https://lucide.dev/) icons.

```
src/
  steps/        one component per workflow step (Start, Zones, Sources, Variables, Builder, Review, Export)
  components/   map, top bar, workflow rail, command palette, memory meter, icons
  lib/          DuckDB setup, Census / TIGERweb / NCES clients, the run pipeline, export writers, app state
e2e/            browser tests and fixtures
docs/           PIPELINE.md: how a run works; DECISIONS.md: choices that are not obvious from the code; VISION.md: where the app is headed
```

[`docs/PIPELINE.md`](docs/PIPELINE.md) walks through a run step by step, from the uploaded zones to the exported
columns. [`docs/DECISIONS.md`](docs/DECISIONS.md) explains the less obvious choices: the pinned DuckDB build, why exports are
written without GDAL, how allocation and margins of error are computed, and what is fetched from where.

## Data sources

- [U.S. Census Bureau API](https://www.census.gov/data/developers.html): ACS 5-year, Decennial 2010 (SF1) and 2020 (DHC), Population
  Estimates
- [TIGERweb](https://tigerweb.geo.census.gov/): counties, and 2010 and 2020 block groups and block internal points
- [NCES](https://nces.ed.gov/): Common Core of Data (public schools), Private School Survey, IPEDS

This product uses the Census Bureau Data API but is not endorsed or certified by the Census Bureau.

## Changes

See [`CHANGELOG.md`](CHANGELOG.md).

## License

[MIT](LICENSE)
