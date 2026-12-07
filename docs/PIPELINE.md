# How a run works

This is the path from an uploaded zone layer to a column of numbers per zone. All of it runs in the browser: data is
fetched from the Census API, TIGERweb and NCES, and every join and sum is SQL in DuckDB-WASM. The code is in
`src/lib/pipeline.ts` unless another file is named. [`DECISIONS.md`](DECISIONS.md) explains why things are done this
way; this page says what is done, in order. The last part, [Build plan](#build-plan), says what is built next and in
what order.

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

## Build plan

What is built next, in order, written from the research behind [`VISION.md`](VISION.md) (read there for the reasons and
for the full list of sources). Each step can ship on its own and none needs a later one. The order puts the work that
needs no new data first, then each new source behind the step that proves it can be reached.

**Facts this plan rests on** (checked 2026-12-06; the sources are listed in `VISION.md` section 12):

- LEHD LODES, BLS QCEW files and the Census PUMS bulk files send no CORS header, so the browser cannot fetch them. A
  GitHub Actions job can republish reduced copies from this site's own origin. GitHub Pages sends
  `Access-Control-Allow-Origin: *` (checked on two other `github.io` sites).
- This repository has no deploy workflow and no Pages site yet (`gh api .../pages` returns 404; the only branches are
  `main` and `dev`). Nothing before step 4 needs a deploy, so the site is not published until the
  [beta gate](#beta-gate) is near; step 0 is that deploy, placed just before step 4.
- Already built, so not repeated below: margins of error per variable (`moe` option, `pipeline.ts`), control-total and
  "parts add up" checks, overlap detection, `data_dictionary.csv`, `methods.md` and `recipe.json` in the export,
  block-weighted and area-weighted allocation, and per-source per-year variable versions. Dasymetric allocation is
  shown in the app but not built.
- Items marked **verify** were not confirmed and are tasks inside their step, not facts.

```mermaid
flowchart LR
  S1[1 Reviewer checks] --> S2[2 Templates]
  S3[3 Relay sizing, local] --> S0[0 Preview deploy]
  S0 --> S4[4 LODES jobs]
  S2 --> S4
  S3 --> S4
  S4 --> S5[5 PUMS and PopulationSim export]
  S2 --> S5
  S4 --> S6[6 R and Python script]
  S5 --> S6
  S6 --> S7[7 Overture spike]
  S5 --> S8[8 Trust: uncertainty and reconciliation]
  S4 --> S8
  S8 --> S9[9 Forecasting]
  S7 -.go.-> S10[10 Built environment and generators]
  S9 --> S11[11 Later]
  S10 --> S11
```

Every step lists: **Goal**, **Why** (the research fact behind it), **Touches** (real paths), **Route** (direct, CI relay or
upload), **Tests** (in the existing pattern: unit tests in `src/lib/*.test.ts`, a fake-server case in
`e2e/fake-census.mjs` and `e2e/engine.mjs`, and a `e2e/real-census.mjs` check against the live service), **Done when**
(a number a test can check), **Needs**, and **Verify**. Every step also adds a line under Unreleased in
[`CHANGELOG.md`](../CHANGELOG.md) and a note in `DECISIONS.md` for any choice that is not obvious.

### Beta gate

The site is not published for planners until every item here is true. Step 0's preview deploy comes earlier and is
labelled "Preview", noindexed and not announced; "beta" is the first time an outside planner is told to rely on it.

- Steps 1, 2 and 4 are done (reviewer checks, templates, jobs by sector).
- At least one template (the four-step file or ActivitySim land use) exports end to end, with its gaps shown as gaps.
- `npm run check`, `npm test` and the e2e suites pass, including `e2e/real-census.mjs`.
- A known-limitations page exists, listing what the app cannot produce (for example parking cost and land-use acres)
  and what each estimate rests on.
- One MPO planner has run the app on their own zones and the notes from that run are in `DECISIONS.md` or the
  changelog.
- A version is tagged (`v0.2.0-beta.1`), the changelog has a dated section for it, and the "Preview" banner becomes a
  "Beta" banner that still points to the limitations page.

### Step 1. Starting checks on the Review step (built)

- **Goal:** some checks a planner can run on a result without writing anything, with no claim to be a standard.
- **Why (read 2026-12-06):** the published guidance found (a federal validation manual and several state agencies'
  model manuals) describes the same checks without numeric limits: sum zones to control totals, map ratios and
  densities, find outliers by robust statistics, look for households with no people. The few numbers that exist differ
  from agency to agency. So the app names no agency and sets no limit; the planner decides what is acceptable.
- **Built:** `src/lib/checks.ts` (pure functions over the result rows) and a "Reasonableness" block in the Review
  sidebar. **Consistency** rules hold in any region: no data, negative counts, households without people or the
  reverse, population not equal to household plus group quarters, households above housing units, fewer than one
  person per household. **Screens** compare zones with each other by robust z-score of log(ratio) (median and MAD,
  threshold 3.5, ratio screens skip zones under 10 households or units): household size, occupancy, and people and
  households per acre (high side only), plus an information-only flag for mostly-group-quarters zones. An optional
  persons-per-household limit is empty until the user sets one. **Study-area rates** (persons per household,
  households per unit, group quarters share) are shown without judgement. Each rule lists its count, a reason, the
  worst examples and "Show on map". A rule a run cannot evaluate is counted as not run, never as passed. `methods.md`
  gets a "Reasonableness checks" section with the limits and counts.
- **Tests:** `src/lib/checks.test.ts` (seeded violations per rule, the optional limit, robust screens, skipped rules,
  the methods text); `e2e/ui-smoke.mjs` opens the panel and sets the limit. On the real Salt Lake County fixture (251
  TAZs, real Census data) the 2020 run raises no consistency findings and flags 13 low-occupancy zones and 2
  group-quarters zones; the 2024 run adds one zone with no data. Whether the 13 are real or false positives has not
  been looked at.
- **Verify:** the 3.5 threshold and the 10-household minimum are this app's choices; check them with an MPO planner on
  real zones.

### Step 1b. Checks you write yourself, inside Review

- **Goal:** anyone can state their own test ("zones where jobs per household is above 5", "households above units")
  and see which zones fail it, without leaving Review and without the app deciding what is acceptable.
- **Why:** agencies disagree on limits, and a planner knows their region. The starting checks should be examples that
  can be read, copied and changed, not a hidden rule set.
- **Design (part of Review, not a new tab).** The Review sidebar's "Reasonableness" block becomes "Checks" with two
  lists, **Starting checks** and **Your checks**. Selecting a check opens it in the panel under the map where the zone
  table and the existing SQL runner already live, with three views of the same thing:
  - **Result:** the flagged zones as a table, plus "Show on map", a count, and an export of the flagged ids.
  - **Builder:** rows of *condition* (a column, a ratio of two columns, a column per acre, or "is an outlier among
    zones") + *operator* + *value or another column*, joined by AND or OR, with a live count. It writes the SQL.
  - **SQL:** the query itself, editable. A check is `SELECT _zid, <reason> FROM result WHERE …`; it must be read-only.
- **The starting checks become SQL.** Each starting check is stored as a SQL string, so a user sees exactly what ran,
  can "Copy to edit", and the TypeScript rules in `checks.ts` are replaced by them (one source of truth). The outlier
  screen is written with DuckDB's `median` and a window, which stays readable.
- **Saving.** Your checks are kept in the browser and written into `recipe.json` and `methods.md` (name, SQL, count),
  so a run can be repeated and reviewed. The R and Python script export (step 6) includes them.
- **Touches:** `src/steps/Review.svelte` (sidebar list, panel views; the SQL runner already exists there), new
  `src/lib/checks.ts` replaced by SQL definitions plus a runner over DuckDB, `src/lib/export.ts` and the recipe.
- **Tests:** each starting check as SQL against a seeded `result` table in `e2e/engine.mjs` gives the same ids as
  today's unit tests; a builder test that conditions produce the expected SQL; a test that a non-SELECT statement is
  refused.
- **Done when:** every starting check reproduces its present result from SQL, a check written in the builder and the
  same one written as SQL flag the same zones, and a saved check survives a recipe round trip.
- **Needs:** step 1.
- **Verify:** how to word "outlier among zones" in the builder so a non-statistician can use it; whether per-acre
  needs a zone-area column added to `result`.

### Step 2. Templates as data

- **Goal:** the planner picks the output they need ("Four-step TAZ file", "ActivitySim land use", "Equity screen") and
  gets its columns, names, grouping and zone-id rule.
- **Why:** employment categories differ by state (Georgia uses four groups; ActivitySim's MTC example uses six
  sector columns), and ActivitySim's example renames `TAZ` to `zone_id` and recodes it zero-based. A template must
  carry these rules.
- **Touches:** new `src/templates/*.json` and `src/lib/templates.ts` (schema, loader, validator); a template choice
  on `src/steps/Start.svelte`; output renaming and recoding in the result step of `pipeline.ts`; `src/lib/export.ts`
  writes the template's data dictionary. A template lists columns by catalogue variable or by expression, and marks
  any column the app cannot produce from open data as a **gap** (exported empty, flagged, and listed in
  `methods.md`).
- **Route:** none.
- **Tests:** schema validation in vitest; a test that every column a template names exists in the catalogue or is
  declared a gap; export test for the zero-based zone id and for renamed columns.
- **Done when:** the ActivitySim template exports a CSV whose header matches the columns that example's configuration
  keeps (`TOTHH, TOTPOP, TOTACRE, RESACRE, CIACRE, TOTEMP, AGE0519, RETEMPN, FPSEMPN, HEREMPN, OTHEMPN, AGREMPN,
  MWTEMPN, PRKCST, OPRKCST, area_type, HSENROLL, COLLFTE, COLLPTE, TOPOLOGY, TERMINAL`, plus district and county), with
  the columns the app cannot fill marked as gaps.
- **Needs:** step 1 (the checks read template columns).
- **Verify:** the NAICS definition of each ActivitySim sector column (the files read do not show it; read the MTC
  model documentation) and the Georgia grouping (it is in the guide's Table 2-2, and is the second template);
  `area_type` thresholds (the example uses `urban_threshold: 4`, `cbd_threshold: 2`, `rural_threshold: 6` in its
  settings, whose units were not confirmed); `RESACRE`, `CIACRE`, parking and `TOPOLOGY` have no open source
  identified, so they stay gaps until one is.

### Step 3. Relay and sizing spike

- **Goal:** decide whether "LODES in the app" fits inside GitHub Pages, before building on it.
- **Why:** LODES is the largest data gap (jobs by sector) and its server sends no CORS header. A state's WAC file for
  one year is small (Rhode Island's 2022 file is 230 KB compressed), but 51 states by 23 years may not fit the 1 GB
  site limit.
- **Touches:** new `scripts/relay/` (download, reduce, write Parquet, write a manifest), run **locally** in this step.
  Its scheduled `.github/workflows/relay.yml` and the `public/data/` files served by Pages come with step 0 and
  step 4. Reduced columns: block id, `C000`, the 20
  `CNS*` sectors, and the job type; nothing demographic. One file per state and year, plus a manifest with source URL,
  retrieval date, checksum and the LODES technical document revision.
- **Route:** CI relay, published on this site's origin once step 0 exists; this step only measures.
- **Tests:** a script that checks every reduced file against its manifest checksum; a vitest test of the reducer on
  a small sample file.
- **Done when:** a table lists, for five states of different sizes, the reduced file size per year, and the full
  projection (states × years kept) is under 600 MB, leaving room for later datasets. If it is not, the plan changes
  to keep the most recent years only plus the years a planner asks for, fetched through the relay on demand.
- **Needs:** nothing (it runs locally).
- **Verify:** whether the Actions runner can reach `lehd.ces.census.gov` reliably (the server is public over HTTPS;
  rate limits were not tested); the file-size projection; `JT00` versus `JT01` as the default job type.

### Step 0. Preview deploy (done just before step 4)

- **Goal:** a GitHub Pages deploy, labelled and unlisted, so the relay has an origin to publish data from. It is **not**
  the beta launch (see the [beta gate](#beta-gate)).
- **Why:** step 4 needs relay files served with CORS from this site. Nothing deploys today. The repository is public, so
  a Pages site would be public too; the safeguards below keep it a preview.
- **Touches:** new `.github/workflows/pages.yml` (build with `npm run build`, upload `dist/`, deploy with the Pages
  actions); `index.html` gets `<meta name="robots" content="noindex">`; a visible "Preview" banner in the app shell
  that links to the known-limitations page; `vite.config.ts` already uses a relative `base`. The build already gzips
  the DuckDB engine.
- **Route:** none.
- **Tests:** the workflow runs `npm run check`, `npm test` and `npm run build` before deploying; the existing e2e
  suites stay local.
- **Done when:** the site loads at its Pages URL, a run on the sample zones completes there, and the workflow fails on
  a type error.
- **Needs:** the repository owner enabling Pages with the "GitHub Actions" source.
- **Verify before this step, with a throwaway deploy** (a separate repository, taken down afterwards, unlinked and
  with the same noindex tag, since it is still public): the base path; the gzipped engine and the self-hosted
  `duckdb-ext` files load; browser calls from the `github.io` origin to the Census API, TIGERweb and NCES; `Range`
  requests get `206` answers on a large file (the header `Accept-Ranges: bytes` is sent, a small file returned `200`);
  and the Pages per-file size limit (none is documented; git rejects pushed files over 100 MB, which may not apply to
  artifacts uploaded by Actions).

### Step 4. Jobs by sector through the existing block split

- **Goal:** a "Jobs" group in the catalogue: total jobs and each of the 20 sectors per zone, grouped by the template.
- **Why:** employment drives trip attractions and is in every model the research looked at (Georgia's required table,
  ActivitySim's sector columns).
- **Touches:** new `lodes` dataset in `src/lib/catalog.ts` and `src/lib/types.ts`; a fetch in `src/lib/fetcher.ts` from
  the relay files; allocation in `src/lib/pipeline.ts` (LODES is already at block level, so jobs are summed by zone
  like block counts, not split); a version rule in `src/lib/versions.ts` for years 2002 to 2024.
- **Route:** CI relay (step 3).
- **Tests:** unit tests for the version rule; a fake relay file in `e2e/fake-census.mjs`; in `e2e/engine.mjs`, jobs
  summed over all zones plus jobs outside zones equal the file's total; a `real-census.mjs` check on one small state.
- **Done when:** for the test state, zone jobs + unallocated jobs = the state file's `C000` exactly, the 20 sectors sum
  to `C000` in every zone, and a county of the sample zones matches the LODES county total.
- **Needs:** steps 0, 2 and 3.
- **Verify:** two cases follow existing rules and must be tested: (1) LODES8 is enumerated by **2020 blocks**, so a run
  whose census setting is 2010 must place jobs by 2020 block points (the app already places blocks of one census into
  the block groups of another by internal point); (2) a target year later than the newest LODES year (2025 now) has
  no version, so the variable is skipped with a note and flagged, as other variables are. Some states lack some years
  (the file set then has no WAC for that state-year); that is the same "no version" flag. County totals from Census
  CBP (direct from the API) are a cross-check, not a source; QCEW needs the relay and waits for a reason to add it.

### Step 5. PUMS and the PopulationSim export

Three parts, each shippable alone.

**5a. Joint household tables from PUMS.**

- **Goal:** households by size × income × vehicles × workers per zone, not only each one alone.
- **Why:** trip production is cross-classified; ACS tables give the margins only, and PUMS gives the joint shape. The
  PUMS 2024 dictionary has the needed fields: `NP`, `HINCP` (with `ADJINC`), `VEH`, `WIF`, `TEN`, `BLD`, `PUMA` (2020
  definition).
- **Touches:** new `src/lib/pums.ts` (Census microdata API fetch by PUMA); a PUMA layer joined to blocks like other
  geographies (TIGERweb); a fitting routine in SQL (iterative proportional fitting from the PUMA's joint table to the
  zone's marginals); a catalogue group "Household cross-classes".
- **Route:** direct, through the Census microdata API with the user's key.
- **Tests:** unit test of the fitting (margins reproduced to 0.001%); fake PUMS rows in the fake server; a real check on
  one PUMA.
- **Done when:** the fitted table's margins equal the zone's ACS margins, and each cell is non-negative.
- **Needs:** step 2 (the template says which classes the model wants).
- **Verify:** the PUMS API's current vintages (the 2024 dictionary exists; whether 2025 PUMS does was unclear), whether a
  key and rate limit allow the pull for a whole region from a browser, and the TIGERweb PUMA layer's availability
  (not checked). Bulk PUMS files on `www2.census.gov` send no CORS header, so the API is the only direct route.

**5b. PopulationSim inputs.**

- **Goal:** an export folder PopulationSim reads as is.
- **Why:** PopulationSim needs a controls file, one control-totals file per geography, a crosswalk, and seed
  households and persons; the app already holds most control values (3.3 of `VISION.md`).
- **Touches:** new `src/lib/popsim.ts`; a "PopulationSim" format in `src/steps/Export.svelte` and
  `src/lib/export.ts`: `controls.csv` (`target, geography, seed_table, importance, control_field, expression`),
  control files with unique column names, a crosswalk whose column names match the settings, a `settings.yaml`, and
  the seed from 5a.
- **Route:** the seed from the microdata API; everything else is local.
- **Tests:** a vitest test of the file shapes; a golden-file comparison against the `example_calm` layout.
- **Done when:** PopulationSim 0.10.0, installed with `uv tool install populationsim` and run on the exported folder
  for the sample zones, completes and its summary tables match the controls to its own tolerance. This run also decides
  whether the settings stub uses `models:` or `run_list: steps:`, because the examples differ.
- **Needs:** 5a, step 4 (workers and jobs controls).
- **Verify:** the tolerance (a Bay Area guide gives 5% relative and ±20 absolute; the official docs were not found to
  state one); integerizer behaviour on Windows (the docs say CVXPY is unavailable there, so the default solver runs);
  group quarters need their own seed and run.

**5c. A synthetic population in the browser.** Not scheduled. Decide after 5b shows whether MPOs want the export or the
population itself (see step 11).

### Step 6. Export the run as an R or Python script

- **Goal:** the same run as a script, next to `recipe.json`.
- **Why:** reproducibility, review and scheduling; the user asked for it.
- **Order:** scheduled after steps 4 and 5 on purpose. From step 4 on, every new source writes its SQL as a function
  that returns the SQL text (`src/lib/sql/*.ts`), not as strings inside `pipeline.ts`, so the generator reuses it
  without a second copy. Step 6 also moves the existing steps' SQL into the same functions.
- **Touches:** new `src/lib/script.ts` (generator), `src/lib/sql/`, the grayed-out options on `src/steps/Export.svelte`,
  and a section in `methods.md`.
- **Route:** none (the script calls the same public services). The Export step shows both options grayed out as
  "Planned" until this step ships.
- **Tests:** run the generated Python (`uv run`) and R scripts on the fixtures against the fake server, and compare
  their output with the app's.
- **Done when:** both scripts reproduce the app's result on the sample zones exactly (integers) or to 1e-9.
- **Needs:** steps 4 and 5.
- **Verify:** the Posit Package Manager snapshot date is set the day the export is implemented and shown to work.

The decisions made for this step:

- **Generated from the recipe.** The script is written from the same settings as `recipe.json`: target year, census,
  census-year source, allocation, options, and each variable's versions with their tables, lines and weights. The
  recipe stays the source of truth; the script is one way to replay it.
- **The same SQL.** DuckDB, with its spatial extension, runs in both R (`duckdb`) and Python (`duckdb`). Steps 3 to 8
  of "How a run works" are SQL in the app, so the scripts can run that SQL nearly as written. This keeps the scripts'
  numbers equal to the app's, and makes it possible to test that they are.
- **Direct requests only.** The scripts would call the Census API, TIGERweb and NCES directly, as the app does (`httr2`
  in R, `requests` in Python), and not through a third-party data service. The Census key would be read from an
  environment variable (`CENSUS_API_KEY`), never written into the script. Data republished by this site's relay is
  fetched from the site.
- **Readable.** One section per step of "How a run works", with the run's own values filled in and comments that say
  what each step does, rather than a call into a package.

And, settled with the user:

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

### Step 7. Overture Maps: a spike with a go or no-go

- **Goal:** find out whether places, buildings and street segments can be queried in the browser.
- **Why:** they are the open source for special generators, dasymetric weights and street density. The test on
  2026-12-06 showed the bucket sends the right CORS headers and answers `Range` requests, yet DuckDB-WASM 1.33.1-dev128
  fails on its files with `stoi: no conversion`. A local server with the same headers works, so the cause is
  unknown. Overture files are large (315 MB to about 0.8 GB each), so there is no cheap fallback.
- **Touches:** a throwaway page under `e2e/out/` first; code in `src/lib/` only on a go.
- **Route:** remote Parquet, or (fallback) a county-extract relay.
- **Tests:** the spike's own script, kept in `e2e/` if it passes.
- **Done when (go):** one named approach returns the count of places inside a county bounding box in under 60 seconds
  and under 100 MB transferred. Approaches in order: a JavaScript Parquet reader that makes its own range requests
  and loads matching rows into DuckDB; a newer DuckDB-WASM build; county extracts cut by the relay. **No-go:** none
  passes, and the app leaves Overture out and says so in `VISION.md`.
- **Needs:** step 3 (for the extract fallback).
- **Verify:** Overture's licence by theme; that a release name pinned in the app stays available (releases appear
  monthly; old ones may be removed).

### Step 8. Trust: uncertainty and reconciliation

- **Goal:** show how reliable each zone's numbers are, and let the planner pick a master control.
- **Why:** margins of error are already computed per variable (`moe` option). What is missing is what a reviewer asks:
  which zones are too uncertain to use, and how sources that disagree get reconciled.
- **Touches:** a coefficient-of-variation column and flag per zone in `pipeline.ts` and `Review.svelte`; a
  reconciliation step (scale lower-priority controls to the master, report the factor) in `pipeline.ts`; text in
  `methods.md`.
- **Route:** none.
- **Tests:** a vitest test of the scaling; an engine test that after reconciliation the totals equal the master.
- **Done when:** with ACS households as the master, zone households sum to it exactly and the report shows each
  factor; a zone above the chosen CV threshold is flagged.
- **Needs:** steps 4 and 5.
- **Verify:** the order of reconciliation (population, households, household population, workers, jobs) with a
  planner; the ACS covariance caveat stays stated in `methods.md`.

### Step 9. Forecasting

- **Goal:** horizon-year files from base-year files and county controls.
- **Why:** the Georgia guide's future-year method is base-year distribution plus region-wide growth controls and
  local plans; every model needs forecast years.
- **Touches:** a CSV upload of county controls on `src/steps/Sources.svelte`; a growth allocation step in `pipeline.ts`
  (proportional to current share, optionally capped by acres or by a user weight layer); one output folder per year.
- **Route:** upload.
- **Tests:** an engine test where growth is allocated and county totals equal the controls.
- **Done when:** each horizon year's county sums equal the uploaded controls, no zone goes negative, and capped zones
  stay at or below their cap.
- **Needs:** step 8.
- **Verify:** whether to include a simple trend option at all (it would be a labelled trend, not a forecast), and
  whether forecasting belongs here or in the MPO's land use tool (an open question in `VISION.md`).

### Step 10. Built environment and special generators (only after step 7 passes)

- **Goal:** area type, street and intersection density, transit access, and a list of special generators.
- **Why:** ActivitySim's land use needs `area_type` and access fields; four-step models need special generators.
- **Touches:** derived columns in `pipeline.ts`; a GTFS upload (zip read in the browser) for stops and headways; a
  special generator table the planner edits; dasymetric weights from building footprints or NLCD.
- **Route:** Overture (if step 7 is a go), GTFS by upload, NLCD by whatever hosting is confirmed.
- **Tests:** a unit test for area type; a fixture GTFS feed; an engine test for dasymetric weights summing to one per
  block group.
- **Done when:** stops-per-zone from a fixture feed equal a hand count, and dasymetric allocation reproduces the
  block-group totals.
- **Needs:** step 7 for the Overture parts; GTFS and area type can go earlier.
- **Verify:** NLCD hosting (the S3 path tried returned 403); HIFLD's status; Smart Location Database v3.0 only as a
  labelled legacy source (its jobs are 2017 and its housing 2018).

### Step 11. Later

- **Synthetic population in the browser** (5c), if step 5b shows demand.
- **CTPP**: needs a separate AASHTO key; to be designed on its own.
- **NCES files** for school years the NCES map server does not cover, and IPEDS enrollment, processed locally (file
  size is the concern; the user said to consider these later).
- **Frozen copies** of the archived CEJST, EJScreen and USDOT ETC data, and QCEW.
- **Community:** templates and sources by pull request, a gallery, and planner-facing guides.
