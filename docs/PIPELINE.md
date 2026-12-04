# How a run works

This is the path from an uploaded zone layer to a column of numbers per zone. All of it runs in the browser: data is
fetched from the Census API, TIGERweb and NCES, and every join and sum is SQL in DuckDB-WASM. The code is in
`src/lib/pipeline.ts` unless another file is named. [`DECISIONS.md`](DECISIONS.md) explains why things are done this
way; this page says what is done, in order.

```mermaid
flowchart TD
  Z[Zone layer] --> Z1[zones: EPSG:4326, repaired, _zid]
  R[Census API catalog] --> P[Plan: census, ACS release, Population Estimates year]
  Z1 --> C[Counties the zones cover]
  C --> B["Census blocks (internal points) joined to zones"]
  P --> V[Each variable's version for the year]
  V --> F{Where is the table published?}
  F -->|"census block"| BS[Sum block counts by zone]
  F -->|"block group, tract or county"| S[Split to blocks by census weights, then sum by zone]
  B --> BS
  B --> S
  N[NCES school and college points] --> NP[Count points by zone]
  BS --> RES[result]
  S --> RES
  NP --> RES
  RES --> Q[Shares, derived columns, rounding, checks]
  Q --> X[Export bundle]
```

## 1. Zones

`importZones` (`src/lib/zones.ts`) copies the uploaded files into DuckDB's virtual file system and reads the layer with
GDAL (`ST_Read`) or the Parquet reader. Geometry is made valid and transformed to EPSG:4326; the original coordinate
system is kept for the export. Each zone gets a row number, `_zid`, and keeps its attributes. Table: **`zones`**.

The Zones step then checks for unique ids and for overlaps (pairs whose overlap is more than 1% of the smaller zone).

## 2. The plan for the target year

`runPlan` decides, from the Census API catalog (`src/lib/releases.ts`) and the run options:

| Item | Rule |
|---|---|
| Census | The chosen census, or by default the last census at or before the year (the first census for earlier years). |
| ACS release | The 5-year release ending in the year, or the nearest earlier one, from 2010 on. |
| ACS geography | The decade's census geography: releases up to 2019 are on 2010 block groups, later ones on 2020. |
| ACS level | Block groups when the release has them on the API (2013 on); otherwise tracts (2010–2012). |
| Population Estimates year | The latest July 1 estimate at or before the year in the census's own series, if scaling is on. |

## 3. Counties and blocks

The zones' convex hull is sent to TIGERweb for the counties it touches; counties that hold less than 0.2% of the zones'
area (slivers from generalized outlines) are dropped.

For each county, TIGERweb returns every block of the census used, with its internal point, population (`POP100`),
housing units (`HU100`) and land area. Each block joins the zone that contains its internal point (the first one, if
zones overlap). A block whose point falls in no zone is kept, so block-group and tract totals stay whole, but adds
nothing to any zone.

Tables: **`blocks_<census>`** (`geoid, bg, county5, pop, hu, aland, pt, _zid`) and **`zone_stats_<census>`**; the views
`blocks` and `zone_stats` point at the census in use. This step starts as soon as zones are loaded, so a run rarely
waits for it.

When the ACS geography is another census's (2020 blocks with ACS 2017), the ACS decade's block-group outlines are read
(`bg_poly_<decade>`) and each block is placed in the one that holds its internal point:
**`blocks_<census>_in_<decade>`**, the same blocks with `bg` set to the ACS block group.

## 4. Which table each variable reads this year

A variable can have several versions: a census table for 2010, one for 2020, an ACS table for every release, an ACS
table for a range of releases (`src/lib/versions.ts`). For the target year the run reads:

1. in a census year, the census's version, unless ACS is chosen for census years (on Year & sources, or by the
   variable itself);
2. otherwise the ACS version whose range covers the year's release, else the all-years ACS version;
3. otherwise the census's version: its counts as of the census;
4. otherwise nothing. The variable is skipped, with a note.

The built-in population and housing variables have census and ACS versions, so outside census years they come from
the year's ACS, split by the census's counts. Every version writes the same output columns.

Before fetching, each table's lines are checked against the release's metadata (`groups/<table>.json`, no key). A table
the release does not have is skipped with a note.

## 5. Fetching, at the finest level published

Each source is requested at its finest level first. A table the API does not publish at a level comes back as rows of
nulls there; those tables are requested again one level up.

| Source | Levels tried, in order |
|---|---|
| Census (2010 SF1, 2020 DHC) | block, tract, county |
| ACS 5-year | block group (2013 on), tract, county |

A table with values at none of these (published only for states) is skipped with a note. Requests are made per
county, 48 variables at a time, four at a time. Responses are cached in the browser (Cache Storage, without the key),
since published releases do not change.

Tables: **`dec_wide`** (census blocks: the census tables read by block, plus the households and group-quarters counts
used as weights), **`acs_wide`** (ACS block groups), and `acs_tr`, `acs_co`, `dec_tr`, `dec_co` for tables read by
tract or county.

## 6. Splitting estimates to blocks

Anything read above the block (ACS at any level, census tables published only by tract or county) is split to the
census's blocks by a weight, then summed by zone. Each block's weight comes from the census used:

| Weight | Block value |
|---|---|
| households | occupied housing units (2020 `H9_001N`, 2010 `H013001`) |
| population | `POP100` |
| housing | `HU100` |
| group quarters | group-quarters population (2020 `P18_001N`, 2010 `P042001`) |
| area | land area (`AREALAND`) |

For a unit *u* (a block group, tract or county; tracts and counties are the first 11 and 5 digits of a block group)
and a zone *z*:

```
share(z, u) = sum of the weight over u's blocks in z  /  sum of the weight over all of u's blocks
zone value  = sum over units u of  share(z, u) × estimate(u)
```

If a unit has none of its weight in the census (ACS reports group quarters where the census counted none), the next
weight is used: group quarters → population → housing; households → housing → population; housing → population;
population → housing. A unit with none of any is left unallocated and reported. Tables: `zb`, `bg_w` and their
`<prefix>_` copies for each level.

**Area weighting** (an option, for ACS only) instead splits each unit by the share of its outline inside each zone;
tract and county outlines are the union of their block groups.

**Margins of error** for a column that sums several lines: `sqrt(sum((share × MOE)²))` over the lines and units (Census
ACS handbook, formula 1). They are approximate after allocation.

## 7. Block counts and points

Census tables read by block, and TIGERweb `POP100`/`HU100` (used without a key), are summed over the blocks in each
zone (`block_out`). With Population Estimates on, census counts used for another year are multiplied by the county's
growth from the census (April 1) to July 1 of the estimate year; this applies to census tables read above the block
too.

NCES public schools, private schools and colleges are points: each is counted in the zone that contains it.

## 8. Result and checks

Every column is joined into **`result`**, one row per zone, in the order the variables were chosen. Then:

- **Shares** (`<name>_SH`): the column divided by the table total, both summed over the zone first.
- **Derived columns** (indexes and rates): computed from the zone sums.
- **Whole numbers** (optional): each column is floored and the remainders are handed out, largest fraction first, so
  the regional total is kept.
- **Checks** for the Review step: each column's zone total against the total of every unit read (the difference is
  what sits outside the zones or could not be split), and, for variables that split a whole table, whether the
  columns add up to its total in every zone.

The run notes say which release and census were used, which tables were read by tract or county, which variables were
skipped and why, and how much was split by a fallback weight.

## 9. Export

`src/lib/export.ts` writes `result` in the chosen formats and coordinate system, with `data_dictionary.csv`,
`methods.md` and `recipe.json`. Parquet and CSV are written by DuckDB, FlatGeobuf by the `flatgeobuf` library, and
Shapefile, GeoPackage, GeoJSON, KML and Excel by the app's own writers (`src/lib/writers.ts`), because GDAL's writers
damage files in this DuckDB-WASM build.

## Not built yet

Parts of the pipeline under consideration. None of them runs today.

### Export the run as an R or Python script

Next to `recipe.json`, the Export step would offer the same run as a script for the user to pick from: an R script, a
Python script, or both. Each script would rerun the whole pipeline outside the browser, from the zone file to the
output file, so a run can be reviewed, scheduled, or changed by hand.

- **Generated from the recipe.** The script is written from the same settings as `recipe.json`: target year, census,
  census-year source, allocation, options, and each variable's versions with their tables, lines and weights. The
  recipe stays the source of truth; the script is one way to replay it.
- **The same SQL.** DuckDB, with its spatial extension, runs in both R (`duckdb`) and Python (`duckdb`). Steps 3 to 8
  above are SQL in the app, so the scripts can run that SQL nearly as written. This keeps the scripts' numbers equal
  to the app's, and makes it possible to test that they are.
- **Direct requests only.** The scripts would call the Census API, TIGERweb and NCES directly, as the app does (`httr2`
  in R, `requests` in Python), and not through a third-party data service. The Census key would be read from an
  environment variable (`CENSUS_API_KEY`), never written into the script.
- **Readable.** One section per step on this page, with the run's own values filled in and comments that say what
  each step does, rather than a call into a package.

Decided:

- **The SQL sits inside the script**, one block per step, not in separate `.sql` files: a single file to share.
- **Zones are read with `sf` in R and `geopandas` in Python**, then handed to DuckDB for the joins and sums.
- **As version-agnostic as possible.** Neither R nor Python has long-term-support releases, so the scripts target the
  current release of each and avoid features that only recent versions have, so older ones keep working. The Python
  script declares its Python version and dependencies in a [PEP 723](https://peps.python.org/pep-0723/) header (a
  `# /// script` block in TOML at the top), which `uv run` and `pipx run` read to set up an environment on their own.
  The R script installs what is missing at the top: with [pak](https://pak.r-lib.org/) when it is installed, else with
  `install.packages()`. Both install from a dated [Posit Package Manager](https://packagemanager.posit.co/) CRAN
  snapshot, pinned to the day the script export is implemented and verified to work, so every user gets the package
  versions it was tested with (and binaries on Windows and macOS). The date is set then, not now; it moves only when
  the export is re-verified against a newer snapshot.

  ```r
  # Packages, from the Posit Package Manager CRAN snapshot this script was verified with.
  options(repos = c(CRAN = "https://packagemanager.posit.co/cran/YYYY-MM-DD"))
  pkgs <- c("sf", "duckdb", "DBI", "httr2", "jsonlite")
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    if (requireNamespace("pak", quietly = TRUE)) pak::pkg_install(missing) else install.packages(missing)
  }
  ```

The Export step shows both as grayed-out "Planned" options.

### Other sources and methods

- **LODES** (jobs by block): LEHD's file server does not allow browser downloads, so it needs a relay.
- **CTPP**: needs a separate AASHTO key; to be designed on its own.
- **County Business Patterns**, and frozen copies of the archived **CEJST**, **EJScreen** and **USDOT ETC** data.
- **NCES files** for school years the NCES map server does not cover, processed locally (file size is the concern).
- **Dasymetric allocation**: block weights refined with NLCD developed land, for zones that split large rural blocks.
