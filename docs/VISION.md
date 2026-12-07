# Vision: Zone Data Studio as a TAZ data desk for small MPOs

This is the target state, not the current state. [PIPELINE.md](PIPELINE.md) describes what is built today, and [DECISIONS.md](DECISIONS.md) records why. Items here are ideas to schedule, not promises. Facts were checked on 2026-12-06 against primary sources (ActivitySim and PopulationSim repositories, the LODES8 and Smart Location Database technical documents, the Georgia DOT socioeconomic data guide, the Census PUMS data dictionary, and live HTTP header tests). Section 12 lists what was read and what could not be checked. Anything still marked **verify** was not confirmed.

## 1. Who it is for

A planner at a small MPO or a rural RTPO who owns the travel model contract but not the data work. They know their zones and their region. They do not write Python or SQL. Today they either pay a consultant for a socioeconomic (SE) dataset, or they copy a neighbouring MPO's spreadsheet and fix it by hand.

**The promise:** open the page, load your zones, pick the base year and the forecast years, and leave with a model-ready zone file plus a document that says where every number came from. No install, no account, no server, and nothing you upload leaves your machine.

Design rules that follow from that person:

- **Defaults first.** A planner who accepts every default gets a defensible, documented file. Every choice is an override, not a prerequisite.
- **Say what is missing.** A variable the app cannot supply from open data is shown as a gap with a way to fill it, never silently zero.
- **Show the map.** Every number can be seen on the map and traced to its source. A planner trusts what they can see.
- **Explain, in planner terms.** "Households by size" and "workers per household", not table IDs. The table ID is one click away for the analyst.
- **Reproducible.** Every run is a recipe file that anyone can re-run and diff.

## 2. Hard constraints

| Constraint | Consequence |
|---|---|
| Hosted on GitHub Pages | Static files only. No backend, no secrets, no scheduled server jobs at runtime. GitHub documents a 1 GB limit on a published site and a soft 100 GB per month bandwidth limit. No per-file limit is documented for Pages, but git itself rejects pushed files over 100 MB (**verify**; deploying built artifacts from Actions may differ). |
| Everything runs in the browser (DuckDB-WASM, MapLibre) | Memory is bounded by the tab (practically 2 to 4 GB for WASM). Work must be chunked by county or state and never hold the whole country. |
| Browser fetches need CORS | A source is usable at runtime only if its host sends CORS headers. Tested on 2026-12-06: the Census API, TIGERweb, Overture's S3 bucket, Mobility Database files and NCES send them; **LEHD LODES, BLS QCEW files, the Census PUMS files on www2.census.gov and the EPA data commons do not.** |
| No API keys shipped in the page | Keys are entered by the user and kept in their browser. Sources that need a key per user (Census API) are fine; sources that need a shared secret are not. |
| Privacy | Zone files, and any local data the planner loads, never leave the browser. |

Two escape hatches keep these constraints livable:

1. **Build-time pipelines.** GitHub Actions can run scheduled jobs that download awkward federal files, reduce them to small Parquet files, and publish them under the project's own Pages site (which serves CORS). The app stays serverless at runtime; the heavy lifting happens in CI. This is how sources that block browsers (LEHD LODES, whose server sends no CORS header) become usable, and how one-off national files become a few megabytes per state.
2. **Remote Parquet with range requests.** DuckDB-WASM can in principle query a Parquet file over HTTP and read only the row groups it needs, from any host that serves CORS and range requests. **Tested 2026-12-06, and it did not work for Overture.** Overture's S3 bucket passes every header check (CORS, the `Range` preflight, `206` answers to plain `fetch`), and a local test server with the same headers works in the app's pinned DuckDB-WASM (1.33.1-dev128). But `read_parquet` on an Overture file fails in Chromium with `stoi: no conversion`, whether given the URL directly or registered with `registerFileURL`. The cause was not found. Overture files are also large (the smallest address file is about 315 MB; places files are about 0.7 to 0.8 GB; none of the themes tested had small files). Workarounds to try, in order: a JavaScript Parquet reader that does its own range requests and loads only the matching rows into DuckDB; or a build-time job that cuts county-sized extracts and publishes them from this site.

## 3. What a travel demand model asks of a zone

This section is the inventory the catalogue grows toward. "Have" means the app produces it now.

### 3.1 State and MPO four-step practice

The Georgia DOT guide for MPO socioeconomic data (undated in the copy read; it names 2020 as the base year and LODES7 as the example) is a good picture of what a small-MPO model needs. Its required TAZ table is: population, households, median income, total employment, retail, service, manufacturing and wholesale employment, K-12 enrollment, university/college enrollment, and acres. For employment it asks for four model categories built from NAICS sectors: **Agriculture, Mining & Construction** (11, 21, 23), **Manufacturing & Transportation, Communication, Utilities & Warehousing** (22, 31-33, 42, 48-49), **Retail** (44-45) and **Service** (51 to 81 and 92). Its recommended sources are the 2020 Census blocks for population and households, ACS block group data for income, LODES WAC plus state labour department and commercial records for jobs, BEA county employment as control totals, and school boards for enrollment.

It also prescribes the checks a reviewer will run. The app does not adopt any agency's limits; it flags only impossible values and lets the planner write their own selections (see `PIPELINE.md`, step 1). The guide's checks, as an example of what reviewers look for:

- Population per household, flagging TAZs above 7 persons per household unless group housing explains it, and drops of more than 0.5 persons per household over 20 years.
- Group quarters (prisons, hospitals, nursing homes, dormitories) removed from the population the model uses, with their staff kept as employment.
- Population and household density per acre, and employment against floor-area ratios (the guide lists 250 sq ft per office employee, 300 retail, 700 wholesale and manufacturing).
- TAZs with no data at all, households with no population, and workforce utilisation (workers against jobs).
- Students per service employee, with about 12 as the typical ratio, flagging zones far above it.
- Written documentation of the method, submitted for review.

Other state models use different category sets (Florida's FSUTMS files use dwelling units and population by single family and multifamily, and Industrial, Commercial and Service employment, from a secondary summary, **verify** against FDOT's own documentation). The lesson is that **the employment categories differ by state**, so the app must hold jobs at the 20 LODES sectors and let a template map them to the model's categories.

| Group | Variables | Typical open sources | Have |
|---|---|---|---|
| Population | Total, household population, group quarters population | Census, ACS, PEP | Yes |
| Households | Households, average size, dwelling units | Census, ACS | Yes |
| Income | Median household income, income classes | ACS B19013, B19001 | Classes only |
| Household segments for trip production | Size, income, vehicles, workers (marginals, or joint tables) | ACS tables; joint from PUMS | Marginals only |
| Dwelling type | Single family, multifamily, mobile home | ACS B25024, PUMS `BLD` | No |
| Employment by sector | The four-to-eight model categories, from the 20 NAICS sectors | LODES WAC, QCEW, CBP (county control) | No |
| Schools | K-12 enrollment; college full and part time | NCES, IPEDS, local boards | Partial |
| Special generators | Airports, hospitals, malls, stadiums, campuses, hotels | Overture places, local lists | No |
| Area | Total acres, and developable or land-use acres | Zone geometry; NLCD | No |
| Hotels and motels | Units or rooms | Local, Overture places | No |

### 3.2 ActivitySim land use

ActivitySim's repository carries the clearest example of a modern zone file. Read from the `prototype_mtc` example (25 zones) it has 42 columns:

`TAZ, DISTRICT, SD, COUNTY, TOTHH, HHPOP, TOTPOP, EMPRES, SFDU, MFDU, HHINCQ1-4, TOTACRE, RESACRE, CIACRE, SHPOP62P, TOTEMP, AGE0004, AGE0519, AGE2044, AGE4564, AGE65P, RETEMPN, FPSEMPN, HEREMPN, OTHEMPN, AGREMPN, MWTEMPN, PRKCST, OPRKCST, area_type, HSENROLL, COLLFTE, COLLPTE, TOPOLOGY, TERMINAL, ZERO, hhlds, sftaz, gqpop`

What matters for this app:

- **What the example's configuration keeps and uses.** Its `settings.yaml` keeps DISTRICT, SD, county_id, TOTHH, TOTPOP, TOTACRE, RESACRE, CIACRE, TOTEMP, AGE0519, the six sector columns RETEMPN, FPSEMPN, HEREMPN, OTHEMPN, AGREMPN and MWTEMPN, PRKCST, OPRKCST, area_type, HSENROLL, COLLFTE, COLLPTE, TOPOLOGY and TERMINAL. Its accessibility step needs only TOTEMP and RETEMPN. Destination-choice size terms use the sector columns, AGE0519, HSENROLL, COLLFTE and COLLPTE. Densities use TOTHH, TOTEMP, RESACRE and CIACRE, and `area_type == 1` marks the central business district. The income quartiles, the other age bands, SFDU and MFDU are in the file but not kept by that example.
- **A model's requirements are its own.** The columns a given model needs are whatever its specification files reference. The app should therefore let a template list the columns, rather than assume this list is universal.
- **The sector columns are a six-way grouping.** The column names match the MTC convention (retail, financial/professional/service, health/education/recreation, other, agriculture and mining, manufacturing and wholesale). The files read did not show the NAICS mapping behind each column, so the template must carry it and the planner must be able to edit it.
- **Zone ids.** The example renames `TAZ` to `zone_id` and recodes it to a zero-based index, so the exporter needs that option.
- **Multi-zone models.** In the PSRC example the land use table is keyed by MAZ and keeps a `TAZ` column, a `maz.csv` maps `MAZ,TAZ`, and a `taz.csv` lists the TAZs. Households carry the MAZ as their home zone. The export should write all three files.
- **Households and persons** (a synthetic population, not zone data) need ids, the zone, income, size, workers and vehicles for households, and age, sex, employment and student status for persons. This is what PopulationSim produces.

### 3.3 PopulationSim

Version 0.10.0 is current in the repository (the documentation site still says 0.5.1, and its install steps are out of date). It balances a PUMS seed to control totals and then integerises.

- **Settings.** `geographies` is an ordered list such as `[REGION, PUMA, TRACT, TAZ]`, with `seed_geography: PUMA`. `input_table_list` names each CSV (seed households, seed persons, the geographic crosswalk, and one control-totals file per geography). Reserved names include `household_weight_col: WGTP`, `household_id_col: hh_id` and `total_hh_control: num_hh`. The examples differ in how they list steps (`models:` in one, `run_list: steps:` in others), so a generator must pick one deliberately and say which version it targets.
- **Controls file.** `controls.csv` has the columns `target, geography, seed_table, importance, control_field, expression`. Example rows: `num_hh,TAZ,households,1000000000,HHBASE,(households.WGTP > 0) & (households.WGTP < np.inf)` and `hh_size_1,TAZ,households,5000,HHSIZE1,households.NP == 1`.
- **Control totals.** One CSV per geography, one row per zone, with the zone id and one column per `control_field`. Column names must be unique across all control files. The CALM example's TAZ file carries `HHBASE, HHSIZE1-4, HHAGE1-4, HHINC1-4` and others, and its tract file carries household workers (`HHWORK0-3`) and dwelling type (`SF, DUP, MF, MH`).
- **Crosswalk.** One row per lowest-level zone with a column for each geography in the settings (the example has `TAZ, BLKGRP, STATEFP, COUNTYFP, TRACTCE, GEOID, PUMA, REGION`). The names must match the settings.
- **Seed.** PUMS-style households and persons (the example uses `SERIALNO, PUMA, WGTP, NP, ...` and `SPORDER, PWGTP, AGEP, ...`) with a household id added. Group quarters use a separate seed and a separate run, and zero-person records must be dropped. Income is expected to be inflated to one year using the PUMS adjustment factor.
- **Outputs.** `synthetic_households.csv` and `synthetic_persons.csv`, plus summaries per geography.
- **Platform note.** The CVXPY integerizer is documented as unavailable on Windows; the default uses OR-Tools.

So for this app, "export PopulationSim inputs" means: per-geography control CSVs with unique column names, a crosswalk whose column names match the settings, a `controls.csv` with the expressions written against the seed's own columns, a `settings.yaml` stub, and (optionally) a PUMS seed for the region's PUMAs. The app already holds most of the control values.

### 3.4 Other consumers

| Consumer | What it needs from a zone file |
|---|---|
| Tour- and activity-based models (CT-RAMP, DaySim, ActivitySim variants) | The ActivitySim list above, with sector employment and enrollment, plus accessibility inputs |
| Land use and scenario tools | Dwelling units by type, employment by sector, zone controls by horizon year |
| Equity and Title VI analysis | Minority, low-income, limited English, zero-vehicle, older and young shares (the app has most) |
| Built-environment analysis | Intersection density, jobs per household, transit access (EPA Smart Location Database variables) |

## 4. The ideal workflow

A guided path that mirrors how an MPO builds its SE file, with an escape to the expert controls at every step.

1. **Start from the model.** Pick a *template*: "Four-step TAZ file", "ActivitySim land use", "PopulationSim controls", "Equity screen". A template is a named list of variables, defaults and an output schema. A planner who does not know the variables asks for the output they need.
2. **Bring your zones.** Drop a shapefile, GeoJSON, GeoPackage or zipped shapefile, or choose a built-in geography (counties, tracts, block groups, MPO and urban area boundaries). The app proposes the key field, validates geometry (invalid, overlapping, slivers, holes) and repairs what it can.
3. **Choose the base year and forecast years.** The app lists which sources exist for each year and what level they are published at (it already does this). It warns where a year is a stretch, for example 2025 when ACS ends in 2024.
4. **Review the plan.** One screen shows every variable, its source, the level it will be read at, the allocation method, and a confidence flag. Gaps are explicit and have a fix button.
5. **Run and watch.** Progress per county and per source. Failed fetches retry and resume. Results appear on the map as they finish.
6. **Check.** A report of control-total reconciliation, outliers, internal consistency (households ≤ dwelling units, household population ≤ population, workers ≤ jobs-age population), comparison with the previous run, and a ranked list of zones to inspect.
7. **Adjust.** Edit a zone's value in a table or on the map, with the change tracked and reversible. Local knowledge (a new subdivision, a closed plant) goes in as an *override layer* on top of the open data, and the report shows the share of values overridden.
8. **Forecast.** Apply growth to the base year: control totals by county for each horizon year from state demographers or the planner's own file, and a rule for distributing the growth to zones (proportional, capacity-limited by developable acres, or from a user-drawn growth layer).
9. **Export.** The zone file in the target model's schema, a data dictionary, a methods document, the recipe, and a script that reproduces it (R or Python; see PIPELINE.md).

## 5. Data catalogue, extended

"Route" says how a source reaches the browser: *direct* (CORS at runtime), *remote parquet* (range requests), *CI relay* (a build-time job publishes a reduced file under this site), or *user upload*. CORS results are from header tests on 2026-12-06.

| Priority | Source | Gives | Route | Checked facts |
|---|---|---|---|---|
| 1 | LEHD LODES8 (WAC, RAC, OD) | Jobs by 20 NAICS sectors at 2020 block, home and work location, flows | CI relay | Files `{st}_wac_S000_JT00_{year}.csv.gz`, years 2002 to 2024 for most states, tech doc rev. 2026-10-19. WAC has `w_geocode`, `C000`, age `CA01-03`, earnings `CE01-03`, sectors `CNS01-CNS20`, race `CR*`, ethnicity `CT*`, education `CD*`, sex `CS*`, firm age `CFA*`, firm size `CFS*`. Job types `JT00-JT05`. **No CORS header**, but the files are small (one state WAC file was 230 KB). |
| 1 | ACS PUMS | Household and person records | Direct via Census API (key), or CI relay for bulk | 2024 dictionary read: `NP`, `HINCP`, `ADJINC`, `VEH`, `WIF`, `TEN`, `BLD`, `PUMA` (2020 definition). 2024 is the final year PUMS design factors are published. The bulk files on www2.census.gov send no CORS header. Whether 2025 PUMS exists was unclear. |
| 1 | Census CBP and BLS QCEW | County jobs by NAICS (control totals) | CBP direct via API; QCEW via CI relay | CBP's API now includes ZIP data from reference year 2019. QCEW files (`{year}_annual_by_area.zip`, 136 MB for 2024) send no CORS header; QCEW also has CSV slices by area. |
| 1 | EPA Smart Location Database v3.0 | Block group density, mix, street and transit access, accessibility | CI relay | Released January 2021 with 2017 jobs, 2018 housing and 2020 GTFS inputs, so it is **dated**. The CSV is 202 MB and the zip 553 MB, on a host without CORS. Includes `D1*`, `D2A_JPHH`, `D2B_E8MIXA`, `D3B`, `D4A`, `D5*`, `NatWalkInd`. Treat as a frozen reference, and compute fresher equivalents where possible. |
| 2 | Overture Maps (places, buildings, transportation, divisions) | POIs, footprints, street segments | Remote parquet (**failed in DuckDB-WASM, see section 2**) | Release 2026-11-18.0 is on S3 with themes addresses, base, buildings, divisions, places and transportation. The bucket sends `Access-Control-Allow-Origin: *`, answers the `Range` preflight, and a STAC catalogue at `stac.overturemaps.org` is also CORS-open. Licence per theme (**verify**). |
| 2 | GTFS | Stops, routes, headways | User upload, or Mobility Database files | `files.mobilitydatabase.org/feeds_v2.csv` sends CORS and supports range requests. Their API needs an account. The catalogue says 6,000+ feeds; it replaced TransitFeeds. |
| 2 | IPEDS, NCES CCD and PSS | College and school enrollment | CI relay, small per state | `nces.ed.gov` answered with CORS headers on its landing page; file endpoints not tested. |
| 2 | NLCD | Developed land for dasymetric weights | **Not confirmed**; the S3 path tried returned 403 | **verify** the current hosting before planning around it. |
| 3 | HIFLD, building footprints, HPMS, FEMA, HUD, USDA | Special generators, counts, overlays | Varies | Not checked. HIFLD layers were reported archived in 2025 (**verify**). |
| 3 | Local parcels, employer lists, enrollment from school boards | The most precise inputs where they exist | User upload | The Georgia guide names school boards, state labour departments and commercial employer files as its main non-Census sources. |
| 3 | State demographer projections, MPO control totals | Horizon-year controls | User upload (CSV) | |

Notes from the checks:

- **LODES is the reason for the CI relay.** Employment is the largest gap and the one source the browser cannot fetch. The relay can reduce each state-year WAC file to block, sector group and total, and publish by state. Whether all 51 states by all years fit inside the 1 GB site limit needs sizing; a rolling window of recent years plus the user's base and forecast years is more realistic.
- **LODES and the zone vintage.** LODES8 is on 2020 blocks. The app already splits and re-aggregates by block, so jobs fit the same machinery. The Georgia guide warns that job records can sit at a headquarters address, can be ungeocoded or duplicated; LODES has its own noise infusion and place-of-work caveats, so jobs by zone are estimates, which the report should say.
- **Smart Location Database is stale.** For built-environment fields the app should prefer fields it computes itself from Overture streets and LODES, and offer SLD only as a labelled legacy source.
- **Census geographies** (TIGER boundaries, urban areas, relationship files for moving across vintages) need no extra source.

## 6. Methods the dream needs

### 6.1 Allocation

The current engine splits any coarse estimate to blocks with a decennial-based weight and re-aggregates to zones. Extend it with a menu of weights, chosen per variable with a sensible default:

- **Areal** (have), **block population or housing** (have), **dasymetric** (NLCD or building footprints), **jobs** (LODES, for employment-related shares), **parcel dwelling units or floor area** (user layer).
- A report of how much of each variable was split rather than read directly, per zone, so a planner sees which zones rest on weak allocation.
- **Uncertainty.** Margins of error already carry through the block split and the zone sum (root of summed squares, ignoring covariance; the `moe` option). What is missing is a coefficient of variation per zone with a flag above a threshold. This is the honest answer for small zones, and it matters for equity screens.

### 6.2 Reconciliation

Control totals are constraints. Where two sources disagree (ACS households vs Census households vs PEP), the planner chooses the master and the app scales the others to it, with the scaling factor reported. Reconcile in this order: population → households → household population → workers → jobs. This is raking at the zone level, using the app's own DuckDB tables.

### 6.3 Population synthesis in the browser

PopulationSim is an iterative proportional fitting and integerisation method (a list-balancer with entropy-based weights, then integer rounding). A browser port is plausible for small regions: PUMS seed, zone controls, weights by iteration, integer draw. Tens of thousands of households run quickly in WASM; hundreds of thousands need a worker and chunking. Two stages:

1. **Emit PopulationSim's inputs** (control totals, crosswalk, controls file, seed). Cheap and useful immediately; the planner runs PopulationSim on their own machine.
2. **Run a synthesiser in the browser** (a compact IPF plus integerisation) and output the synthetic household and person files, with a validation report against controls. Later, and only if stage 1 shows demand.

### 6.4 Forecasting

- County controls by horizon year, from an upload or from a simple trend (ratio of the last two censuses or ACS periods; clearly labelled as a trend, not a forecast).
- Growth allocation: proportional to current share, constrained by developable acres and zone capacity, or driven by a user-drawn weight layer.
- Output the same schema for every horizon year, so the model run is one folder per year.

### 6.5 Area type and derived fields

Compute from the data already in the run, with the formulas in the methods document: densities (households, population, jobs per acre), area type by thresholds the user can edit, an activity density combining population and jobs, job-to-household balance, and distance-based access fields from the street and transit layers.

## 7. Interface ideas

- **One screen per decision**, a step bar, and a persistent map. Keep the current stepper and add the model-template choice at the start.
- **Zone inspector.** Click a zone and see each variable, its source, its method, its margin of error, and the blocks that fed it. Edit in place.
- **Compare mode.** Two runs, two years, or the app's value against the planner's own number, shown as a map and a ranked table.
- **Plain-language mode.** Hide table IDs, show the variable's meaning and the one-line method. An "analyst" toggle shows the SQL.
- **Methods document generator.** The report writes itself from the run: sources, vintages, allocation rules, flags, overrides, and caveats. Planners need this for the model documentation and for review.
- **Saved projects.** A project file (recipe, overrides, zone geometry hash) stored in the browser and downloadable. Reopening it reproduces the run.
- **Accessibility and offline.** Keyboard and screen reader support; a service worker so a loaded project and its cached Census responses work offline.

## 8. Architecture of the dream

```
GitHub Pages (static)
  ├─ app (Svelte + MapLibre + DuckDB-WASM, in Web Workers)
  ├─ /data  reduced Parquet per state, built by CI (LODES, SLD, IPEDS, NCES, HIFLD, frozen archives)
  └─ /templates  model templates (variables, schema, checks) as JSON

Browser
  ├─ OPFS or IndexedDB: cached Census responses, PUMS pulls, user zones, projects
  ├─ DuckDB-WASM: spatial extension, Parquet over HTTP range, all allocation in SQL
  └─ Workers: fetch pool, allocation, synthesis, export

GitHub Actions (build time only)
  └─ scheduled fetch → reduce → publish Parquet + manifest; fail the build if a source changed shape
```

Points worth settling early:

- **Manifest.** Each published dataset has a small JSON manifest (source, vintage, retrieved date, licence, column meanings, checksum). The app reads manifests to know what is available and prints them in the methods document.
- **Templates as data.** A model template is a JSON file, so MPOs and consultants can contribute one (for example "our TDM's zone schema") by pull request, with no code change.
- **Plugins for sources.** A source is a manifest plus a small adapter (how to fetch, at what level, how to allocate). The Census adapters in the app today become the first plugins.
- **Test with fakes and with the real service.** The current suite already does this for the Census API; extend it to each new adapter, and have CI check that each relay still builds.
- **Storage.** Browser storage quotas are generous but finite; show usage and let the planner clear caches.

## 9. Output formats

| Output | For |
|---|---|
| CSV, Parquet, GeoPackage, GeoJSON, Shapefile (have most) | General GIS and models |
| TransCAD (`.bin`/CSV with dictionary), Cube, VISUM-friendly CSV | Four-step packages |
| ActivitySim `land_use.csv` (and `maz.csv`, `taz.csv` for multi-zone), with an option for zero-based zone ids | ActivitySim |
| PopulationSim control CSVs (one per geography, unique column names), `geo_cross_walk.csv` (column names matching the settings), `controls.csv`, a `settings.yaml` stub, seed files | PopulationSim |
| Data dictionary and methods document (Markdown, HTML, PDF) | Documentation and review |
| `recipe.json` (have), R and Python script (planned) | Reproducibility |

## 10. Staged roadmap

The step-by-step build order, with files, tests and numeric completion criteria, is in
[PIPELINE.md](PIPELINE.md#build-plan). In short:

- **Step 1.** **Reviewer checks** from data the app already has.
- **Step 2.** **Templates as data**: columns, sector grouping, zone-id rules, gaps shown as gaps.
- **Step 3.** **Relay and sizing spike** for LODES, run locally.
- **Step 0.** **Preview deploy**, unlisted and noindexed, just before step 4 (the relay needs an origin). Publishing for planners waits for the beta gate.
- **Step 4.** **Jobs by sector** through the existing block split.
- **Step 5.** **PUMS joint household tables and the PopulationSim export**, accepted only when PopulationSim runs on it.
- **Step 6.** **R and Python script export**, after the sources that feed it.
- **Step 7.** **Overture spike** with a go or no-go.
- **Step 8.** **Trust**: per-zone uncertainty flags and reconciliation (margins of error themselves are already built).
- **Step 9.** **Forecasting.**
- **Step 10.** **Built environment and special generators**, if step 7 passes.
- **Step 11.** **Later**: browser synthesis, CTPP, local NCES files, archived datasets, community templates.

## 11. Risks and open questions

- **CORS and licence changes.** A source can stop serving browsers or change terms. Mitigation: freeze copies in CI where the licence allows, and record vintage and licence in each manifest.
- **Memory and time.** Statewide work in a tab is heavy. Mitigation: process by county, stream Parquet, keep geometry simplified for display and exact for allocation.
- **Federal data churn.** Some tools (CEJST, EJScreen, ETC) were archived. Treat federal sites as unreliable, and keep a manifest that can say "frozen on this date".
- **Over-claiming accuracy.** Small zones from ACS carry wide margins. The app must show uncertainty and never present an estimate as a count.
- **Disclosure and local data.** A planner may load confidential parcel or employer data. It stays in the browser; the app should say so, and the recipe must never embed it.
- **Maintenance load.** More sources means more breakage. Each adapter needs a test against the real service and an owner, and the community stage should come with a clear support policy.

Questions for the author:

1. Which model software do the target MPOs use most (TransCAD, Cube, VISUM, ActivitySim)? That sets the first template.
2. Is a PUMS-based joint household distribution worth doing before employment, or after?
3. How many sources should be CI relays (more reliable, more to maintain) versus direct browser fetches (simpler, more fragile)?
4. Should forecasting live in this app, or stop at the base year and hand the forecast to the MPO's land use tool?

## 12. What was checked, and what was not

Checked on 2026-12-06:

- **ActivitySim** (GitHub main): `prototype_mtc` and `placeholder_psrc` land use headers, `settings.yaml`, `accessibility.yaml`, `annotate_landuse.csv`, `destination_choice_size_terms.csv`, household and person headers. The documentation site could not be read (it renders in JavaScript), and the other multi-zone examples (SEMCOG, ARC, MWCOG, two-zone, SANDAG) were not opened. Several columns (PRKCST, OPRKCST, TOTACRE, TOTPOP, the age bands, income quartiles) were not found in the specification files read, which does not prove they are unused; most remaining use would be in the location and preprocessor files, which were not read.
- **PopulationSim** (GitHub master, docs site): settings, `controls.csv`, control totals, crosswalk and seed headers in `example_calm` and `example_test`, plus the docs' input and output lists. No open tool that generates controls from ACS was verified (Bay Area MTC's control utilities were named as a lead only).
- **LODES8** technical document revision 2026-10-19 (WAC column list, file naming, years 2002 to 2024), and a header test on a state file.
- **EPA SLD v3.0** user guide (variable names, vintages), and header tests.
- **Georgia DOT SE development guide**: required fields, employment categories and reasonableness checks. The Illinois small and medium MPO study was fetched but not read.
- **ACS PUMS** 2024 data dictionary (first part), **QCEW** and **CBP** pages, **Mobility Database** FAQ.
- **HTTP header tests** (CORS, range support) on LODES, QCEW, PUMS files, Census API, TIGERweb, Overture S3, the Overture STAC catalogue, Mobility Database, EPA data commons, NCES, GitHub raw files.

Not confirmed, and to settle before building:

- NCHRP Report 716's own category tables (the host was unreachable), the TMIP validation manual, and the zonal data fields of any state model other than Georgia. Florida's description above comes from a search summary only.
- Overture licences by theme. DuckDB-WASM reading the Overture bucket was tested and failed with `stoi: no conversion` (cause unknown; plain `fetch` with `Range` works). Whether a newer DuckDB-WASM build fixes it was not tested.
- NLCD's current hosting; HIFLD's status; IPEDS and CCD file hosting and CORS; the BTS NTAD transit layers; Transitland's key rules.
- The latest CBP reference year, and whether 2025 PUMS exists.
- The GitHub Pages per-file limit.
