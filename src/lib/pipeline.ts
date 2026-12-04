import { acsPath, decPath, fetchSmallArea, groupQuartersVar, householdsVar, lineVar, pepFactors } from './census'
import { exec, ident, query, tableFromJson, type Row } from './db'
import { KeyError, pool } from './fetcher'
import { layerPoints, pointLayerName, pointLayerYear, publicSchools, schoolYearFor, schoolYearLabel, type PointLayer, type School } from './nces'
import { acsFor, acsHasBg, acsGeography, censusFor, lastCensus, loadReleases, pepYearFor, type Releases } from './releases'
import { blockGroupPolygons, blockPoints, countiesFor } from './tiger'
import type { CountyRef, OutColumn, RunOptions, VariableDef, Weight } from './types'

export interface RunInput {
  defs: VariableDef[]
  year: number
  key: string
  bbox: [number, number, number, number]
  idField: string
  keepFields: string[]
  /** Identifies the uploaded zones, so their blocks are read once. */
  geoKey: string
  options: RunOptions
}

export interface ColumnQa {
  name: string
  label: string
  dataset: VariableDef['dataset']
  zones: number
  region: number
  /** Block-group amounts that could not be split because every block in the group had zero weight. */
  unallocated: number
}

/** Columns written next to a variable's own: shares of the table total and margins of error. */
export interface ExtraColumn {
  name: string
  of: string
  kind: 'share' | 'moe' | 'derived'
  label: string
  def: string
  formula?: string
}

export interface PartsCheck {
  def: string
  label: string
  zonesOk: number
  zones: number
  maxDiff: number
}

export interface RunResult {
  /** Census whose blocks were used. */
  census: number
  counties: CountyRef[]
  blocks: number
  blocksInZones: number
  schools: number
  /** Points counted per location layer (private schools, colleges). */
  points: { layer: string; n: number }[]
  zonesWithoutBlocks: number
  vintages: { census?: number; acs?: number; dec?: number; nces?: string; pep?: string; private?: string; college?: string }
  allocation: RunOptions['allocation']
  integerized: boolean
  columns: ColumnQa[]
  extras: ExtraColumn[]
  parts: PartsCheck[]
  notes: string[]
  ms: number
}

export type Progress = (stage: string, detail?: string) => void

const q = ident
const num = (v: unknown) => Number(v ?? 0)

/** Sum of signed terms over a table alias, e.g. (coalesce(a."X",0) - coalesce(a."Y",0)). */
const termSql = (alias: string, c: OutColumn) =>
  '(' + c.terms.map((t, i) => `${t.sign === -1 ? '-' : i ? '+' : ''} coalesce(${alias}.${q(t.v)}, 0)`).join(' ') + ')'

/** ACS margin of error of a sum of lines: root of the summed squares (Census ACS handbook, formula 1). */
const moeVar = (v: string) => v.replace(/E$/, 'M')
const moeSql = (alias: string, c: OutColumn) =>
  `sqrt(${c.terms.map((t) => `pow(greatest(coalesce(${alias}.${q(moeVar(t.v))}, 0), 0), 2)`).join(' + ')})`

/** Load API records into a table with one DOUBLE column per variable (an empty table when nothing came back). */
async function tableFromRecords(table: string, idCol: string, recs: Map<string, Record<string, number>>, vars: string[]) {
  if (!recs.size) {
    await exec(`CREATE OR REPLACE TABLE ${table} AS SELECT ''::VARCHAR AS ${idCol}${vars.map((v) => `, 0::DOUBLE AS ${q(v)}`).join('')} WHERE false`)
    return
  }
  await tableFromJson(`${table}_j`, [...recs].map(([id, rec]) => ({ [idCol]: id, ...rec })))
  await exec(`CREATE OR REPLACE TABLE ${table} AS SELECT ${idCol}::VARCHAR AS ${idCol}${vars.map((v) => `, ${q(v)}::DOUBLE AS ${q(v)}`).join('')} FROM ${table}_j`)
  await exec(`DROP TABLE ${table}_j`)
}

const TIGER_FIELD: Record<string, string> = { POP100: 'pop', HU100: 'hu' }
const WEIGHTS: Weight[] = ['households', 'population', 'housing', 'area', 'gq']
/**
 * Weights tried in turn when a block group has none of a weight in the census (an ACS estimate of group quarters or
 * households where the census counted none): the block group is then split by the next weight it has.
 */
const FALLBACK: Record<Weight, Weight[]> = {
  households: ['households', 'housing', 'population'],
  gq: ['gq', 'population', 'housing'],
  housing: ['housing', 'population'],
  population: ['population', 'housing'],
  area: ['area'],
}
/** The weight an ACS column is split by. */
const wOf = (c: OutColumn, d: VariableDef): Weight => c.weight ?? d.weight
/** Weights that need a Decennial count per block (the others come with the TIGERweb blocks). */
const decWeights = (defs: VariableDef[]) => new Set(defs.flatMap((d) => d.columns.map((c) => wOf(c, d))).filter((w) => w === 'households' || w === 'gq'))

// ---------------------------------------------------------------- Geography (read once per upload and census)

export interface Geography {
  /** Census whose blocks these are. */
  census: number
  counties: CountyRef[]
  blocks: number
  blocksInZones: number
  ms: number
}

/** Tables holding one census's blocks (matched to zones) and per-zone block statistics. */
export const blocksTable = (census: number) => `blocks_${census}`
export const zoneStatsTable = (census: number) => `zone_stats_${census}`
const bgPolyTable = (census: number) => `bg_poly_${census}`

let zoneKey = ''
let countiesP: Promise<CountyRef[]> | null = null
const blockSets = new Map<number, { promise: Promise<Geography>; progress: Progress }>()
const bgSets = new Map<number, Promise<number>>()
/** Blocks of one census placed in another census's block groups, by `${blocks}|${bgs}`. */
const crossSets = new Map<string, Promise<string>>()

/** New zones: forget the geography read for the previous ones. */
function forZones(key: string) {
  if (zoneKey === key) return
  zoneKey = key
  countiesP = null
  blockSets.clear()
  bgSets.clear()
  crossSets.clear()
}

/** Counties that hold a real share of the zones; edge slivers from generalized outlines are dropped. */
function zoneCounties(bbox: RunInput['bbox'], progress: Progress): Promise<CountyRef[]> {
  countiesP ??= (async () => {
    progress('Finding counties', 'TIGERweb')
    const [h] = await query(`SELECT ST_AsGeoJSON(ST_SimplifyPreserveTopology(ST_ConvexHull(ST_Union_Agg(geom)), 0.001)) AS gj FROM zones`)
    const hullGeom = h?.gj ? JSON.parse(String(h.gj)) : null
    const candidates = await countiesFor(hullGeom?.type === 'Polygon' ? hullGeom.coordinates : null, bbox)
    await tableFromJson('county_c', candidates.map((c, i) => ({ i, gj: JSON.stringify(c.geometry ?? null) })))
    const overlap = await query(`WITH u AS (SELECT ST_Union_Agg(geom) AS g FROM zones)
      SELECT c.i, ST_Area(ST_Intersection(ST_MakeValid(ST_GeomFromGeoJSON(c.gj)), u.g)) / nullif(ST_Area(u.g), 0) AS share
      FROM county_c c, u WHERE c.gj <> 'null'`)
    const share = new Map(overlap.map((r) => [num(r.i), num(r.share)]))
    const counties = candidates.filter((_, i) => !share.size || (share.get(i) ?? 0) > 0.002).map(({ geometry: _g, ...c }) => c)
    if (!counties.length) throw new Error('No US counties intersect the zones. Check the layer’s coordinate system.')
    return counties
  })().catch((e) => {
    countiesP = null
    throw e
  })
  return countiesP
}

/**
 * Counties the zones cover and every block of one census in them, matched to zones by internal point (table
 * `blocks_<census>`, and the view `blocks` for the SQL console). Started as soon as zones are loaded, so the first run
 * does not wait for it; concurrent callers share one fetch.
 */
export function prepareGeography(key: string, bbox: RunInput['bbox'], opts: { census?: number; progress?: Progress } = {}): Promise<Geography> {
  forZones(key)
  const census = opts.census ?? 2020
  const progress = opts.progress ?? (() => {})
  const have = blockSets.get(census)
  if (have) {
    have.progress = progress
    return have.promise
  }
  const state = { progress, promise: null as unknown as Promise<Geography> }
  const say: Progress = (s, d) => state.progress(s, d)
  state.promise = readBlocks(key, bbox, census, say).catch((e) => {
    if (blockSets.get(census) === state) blockSets.delete(census)
    throw e
  })
  blockSets.set(census, state)
  return state.promise
}

/** True once one census's geography for these zones is ready (no fetch pending). */
export const geographyReady = async (key: string, census = 2020) =>
  zoneKey === key && blockSets.has(census) ? blockSets.get(census)!.promise.then(() => true, () => false) : false

async function readBlocks(key: string, bbox: RunInput['bbox'], census: number, progress: Progress): Promise<Geography> {
  const t0 = performance.now()
  const counties = await zoneCounties(bbox, progress)
  let doneCounties = 0
  const stage = `Reading ${census} blocks`
  progress(stage, `0 of ${counties.length} counties`)
  const blockLists = await pool(counties, 3, async (c) => {
    const pts = await blockPoints(c, census)
    progress(stage, `${++doneCounties} of ${counties.length} counties`)
    return pts
  })
  if (zoneKey !== key) throw new Error('The zones changed while their blocks were read.')
  const blocks = blockLists.flat()
  const raw = `blocks_raw_${census}`
  const bt = blocksTable(census)
  await tableFromJson(raw, blocks.length ? blocks : [{ geoid: '', pop: 0, hu: 0, aland: 0, lon: 0, lat: 0 }])
  progress('Matching blocks to zones')
  // A 2010 block that was split after the census appears once per part; its counts are those of the census block.
  await exec(`CREATE OR REPLACE TABLE ${bt} AS
    WITH b AS (SELECT geoid::VARCHAR AS geoid, max(pop)::DOUBLE AS pop, max(hu)::DOUBLE AS hu, sum(aland)::DOUBLE AS aland,
                 ST_Point(any_value(lon), any_value(lat)) AS pt FROM ${raw} WHERE geoid <> '' GROUP BY geoid)
    SELECT b.geoid, left(b.geoid, 12) AS bg, left(b.geoid, 5) AS county5, b.pop, b.hu, b.aland, b.pt, z._zid
    FROM b LEFT JOIN zones z ON ST_Intersects(z.geom, b.pt)
    QUALIFY row_number() OVER (PARTITION BY b.geoid ORDER BY z._zid) = 1`)
  await exec(`DROP TABLE ${raw}`)
  await exec(`CREATE OR REPLACE TABLE ${zoneStatsTable(census)} AS
    SELECT _zid, count(*) AS blocks, count(DISTINCT bg) AS bgs, mode(county5) AS county5, sum(pop) AS pop, sum(hu) AS hu
    FROM ${bt} WHERE _zid IS NOT NULL GROUP BY _zid`)
  await showBlocks(census)
  const [bz] = await query(`SELECT count(*) AS n, count(_zid) AS inz FROM ${bt}`)
  return { census, counties, blocks: num(bz.n), blocksInZones: num(bz.inz), ms: Math.round(performance.now() - t0) }
}

/** Point the `blocks` and `zone_stats` views (SQL console, tests) at one census's tables. */
async function showBlocks(census: number) {
  // A table of the same name can be left in the database by an earlier version of the app (the engine outlives a
  // hot reload), and CREATE OR REPLACE VIEW cannot replace a table.
  for (const r of await query(`SELECT table_name AS n FROM duckdb_tables() WHERE table_name IN ('blocks', 'zone_stats') AND schema_name = 'main'`))
    await exec(`DROP TABLE ${q(String(r.n))}`)
  await exec(`CREATE OR REPLACE VIEW blocks AS SELECT * FROM ${blocksTable(census)}`)
  await exec(`CREATE OR REPLACE VIEW zone_stats AS SELECT * FROM ${zoneStatsTable(census)}`)
}

/** Block-group outlines of one census's geography for the zones' counties (table `bg_poly_<census>`), read on first use. */
export function prepareBlockGroups(key: string, counties: CountyRef[], census: number, progress: Progress = () => {}): Promise<string> {
  forZones(key)
  const table = bgPolyTable(census)
  const have = bgSets.get(census)
  if (have) return have.then(() => table)
  const promise = (async () => {
    let done = 0
    const stage = `Reading ${census} block-group outlines`
    progress(stage, `0 of ${counties.length} counties`)
    const lists = await pool(counties, 3, async (c) => {
      const f = await blockGroupPolygons(c, census)
      progress(stage, `${++done} of ${counties.length} counties`)
      return f
    })
    const rows = lists.flat().map((f) => ({ bg: String(f.properties?.GEOID ?? ''), gj: JSON.stringify(f.geometry) }))
    await tableFromJson(`${table}_j`, rows.length ? rows : [{ bg: '', gj: 'null' }])
    await exec(`CREATE OR REPLACE TABLE ${table} AS
      SELECT bg::VARCHAR AS bg, ST_MakeValid(ST_GeomFromGeoJSON(gj)) AS geom FROM ${table}_j WHERE bg <> '' AND gj <> 'null'`)
    await exec(`DROP TABLE ${table}_j`)
    const [r] = await query(`SELECT count(*) AS n FROM ${table}`)
    return num(r.n)
  })().catch((e) => {
    bgSets.delete(census)
    throw e
  })
  bgSets.set(census, promise)
  return promise.then(() => table)
}

/**
 * The blocks used to split ACS block groups, with `bg` set to the ACS release's block group. When the blocks come
 * from the same census as the ACS geography, that is the block's own block group. Otherwise each block is placed in
 * the block group (of the ACS geography) that holds its internal point.
 */
async function blocksForAcs(key: string, counties: CountyRef[], census: number, acsGeo: number, progress: Progress): Promise<string> {
  const bt = blocksTable(census)
  if (census === acsGeo) return bt
  const id = `${census}|${acsGeo}`
  let p = crossSets.get(id)
  if (!p) {
    p = (async () => {
      const poly = await prepareBlockGroups(key, counties, acsGeo, progress)
      progress(`Placing ${census} blocks in ${acsGeo} block groups`)
      const t = `blocks_${census}_in_${acsGeo}`
      await exec(`CREATE OR REPLACE TABLE ${t} AS
        SELECT b.* REPLACE (p.bg AS bg) FROM ${bt} b JOIN ${poly} p ON ST_Intersects(p.geom, b.pt)
        QUALIFY row_number() OVER (PARTITION BY b.geoid ORDER BY p.bg) = 1`)
      return t
    })().catch((e) => {
      crossSets.delete(id)
      throw e
    })
    crossSets.set(id, p)
  }
  return p
}

/** Current geography of one census, if it has been read for these zones. */
export async function currentGeography(key: string, census = 2020): Promise<Geography | null> {
  if (zoneKey !== key || !blockSets.has(census)) return null
  return blockSets.get(census)!.promise.catch(() => null)
}

// ---------------------------------------------------------------- Zone checks

export interface Overlap {
  a: number
  b: number
  km2: number
}

/**
 * Pairs of zones whose interiors overlap by more than 1% of the smaller zone. Thinner slivers along shared edges
 * (common in generalized boundary files) are ignored: block points there still count once. Ellipsoidal areas.
 */
export async function findOverlaps(): Promise<Overlap[]> {
  // Zones are stored lon/lat; say so for the ellipsoidal area (transforms elsewhere pass always_xy themselves).
  await exec('SET geometry_always_xy = true')
  const rows = await query(`WITH z AS (SELECT _zid, ST_MakeValid(ST_ReducePrecision(geom, 1e-6)) AS g FROM zones),
    p AS (SELECT a._zid AS a, b._zid AS b, ST_CollectionExtract(ST_Intersection(a.g, b.g), 3) AS x,
                 least(ST_Area_Spheroid(a.g), ST_Area_Spheroid(b.g)) AS small
          FROM z a JOIN z b ON a._zid < b._zid AND ST_Intersects(a.g, b.g))
    SELECT a, b, ST_Area_Spheroid(x) / 1e6 AS km2 FROM p WHERE ST_Area_Spheroid(x) > 0.01 * small`)
  return rows.map((r) => ({ a: num(r.a), b: num(r.b), km2: num(r.km2) }))
}

// ---------------------------------------------------------------- Shares of block groups

/**
 * How each block group's estimates are shared among zones: table `<p>zb (_zid, bg, s_<weight>)`, plus the block and
 * block-group weights it came from. Block-weighted uses the census blocks in `blockTbl`, with households and
 * group-quarters population from `decTable` when their columns are given (else housing units and population);
 * area-weighted intersects zones with the block-group outlines in `poly`.
 */
async function buildShares(p: string, blockTbl: string, decTable: string, cols: { households?: string; gq?: string }, area: boolean, poly: string, zids?: number[], unit: 'bg' | 'tract' = 'bg') {
  // Tracts are the first 11 digits of a block group; their outlines are the union of their block groups'.
  const unitOf = (x: string) => (unit === 'tract' ? `left(${x}, 11)` : x)
  const weightExpr: Record<Weight, string> = {
    households: cols.households ? `coalesce(d.${q(cols.households)}, 0)` : 'b.hu',
    population: 'b.pop',
    housing: 'b.hu',
    area: 'b.aland',
    gq: cols.gq ? `coalesce(d.${q(cols.gq)}, 0)` : 'b.pop',
  }
  const only = zids?.length ? `IN (${zids.join(',')})` : ''
  if (area) {
    await exec(`CREATE OR REPLACE TABLE ${p}zb AS
      WITH zz AS (SELECT _zid, ST_MakeValid(ST_ReducePrecision(geom, 1e-6)) AS g FROM zones ${only ? `WHERE _zid ${only}` : ''}),
           pp AS (${unit === 'tract'
             ? `SELECT left(bg, 11) AS bg, ST_MakeValid(ST_Union_Agg(ST_ReducePrecision(geom, 1e-6))) AS g FROM ${poly} GROUP BY 1`
             : `SELECT bg, ST_MakeValid(ST_ReducePrecision(geom, 1e-6)) AS g FROM ${poly}`}),
           x AS (SELECT z._zid, p.bg, ST_Area(ST_Intersection(z.g, p.g)) / nullif(ST_Area(p.g), 0) AS s
                 FROM zz z JOIN pp p ON ST_Intersects(z.g, p.g))
      SELECT _zid, bg, ${WEIGHTS.map((w) => `s AS s_${w}`).join(', ')} FROM x WHERE s > 0`)
    return
  }
  await exec(`CREATE OR REPLACE TABLE ${p}block_w AS
    SELECT b.geoid, ${unitOf('b.bg')} AS bg, b._zid, ${WEIGHTS.map((w) => `${weightExpr[w]}::DOUBLE AS w_${w}`).join(', ')}
    FROM ${blockTbl} b LEFT JOIN ${decTable} d ON d.geoid = b.geoid`)
  await exec(`CREATE OR REPLACE TABLE ${p}bg_w AS SELECT bg, ${WEIGHTS.map((w) => `sum(w_${w}) AS w_${w}`).join(', ')} FROM ${p}block_w GROUP BY bg`)
  await exec(`CREATE OR REPLACE TABLE ${p}zb AS
    SELECT bw._zid, bw.bg, ${WEIGHTS.map((w) => `coalesce(${FALLBACK[w].map((f) => `sum(bw.w_${f}) / nullif(any_value(gw.w_${f}), 0)`).join(', ')}, 0) AS s_${w}`).join(', ')}
    FROM ${p}block_w bw JOIN ${p}bg_w gw ON gw.bg = bw.bg WHERE bw._zid ${only || 'IS NOT NULL'} GROUP BY bw._zid, bw.bg`)
}

/**
 * A Decennial definition in a given census's codes: as written, from its `byCensus` alternative, or null when it
 * has none for that census (a table built from the other census).
 */
export function decInCensus(d: VariableDef, census: number): VariableDef | null {
  if (d.dataset !== 'dec') return d
  if ((d.census ?? 2020) === census) return d
  const alt = d.byCensus?.[census]
  return alt ? { ...d, table: alt.table, columns: alt.columns.map((c, i) => ({ ...c, name: d.columns[i]?.name ?? c.name })), census } : null
}

/**
 * A definition as a run for this year uses it. A Decennial variable with an ACS version reads the target year's ACS
 * block groups (split to blocks by the census's counts) in every year but the census year itself; otherwise it is the
 * census's block count, in that census's codes.
 */
export function defForYear(d: VariableDef, census: number, year: number, acs: number | null): VariableDef | null {
  if (d.dataset === 'dec' && d.acsYears && year !== census && acs) {
    const a = d.acsYears
    const { byCensus: _b, acsYears: _a, census: _c, ...rest } = d
    return { ...rest, dataset: 'acs5', table: a.table, weight: a.weight, columns: a.columns.map((c, i) => ({ ...c, name: d.columns[i]?.name ?? c.name })) }
  }
  return decInCensus(d, census)
}

/** The census, ACS release and Population Estimates year a run uses for a target year. */
export function runPlan(rel: Releases, year: number, options: Pick<RunOptions, 'census' | 'pep'>) {
  const census = censusFor(rel, year, options.census)
  const acs = acsFor(rel, year)
  return {
    census,
    acs,
    acsGeo: acs ? acsGeography(acs) : null,
    /** False when the ACS release is on the API by tract only. */
    acsBg: acs ? acsHasBg(rel, acs) : false,
    pepYear: options.pep ? pepYearFor(rel, census, year) : null,
  }
}

// ---------------------------------------------------------------- Builder preview

export interface PreviewInput {
  def: VariableDef
  /** Every line of the table, fetched once so recipe changes only re-sum. */
  lines: string[]
  key: string
  geoKey: string
  bbox: RunInput['bbox']
  year: number
  idField: string
  allocation: RunOptions['allocation']
  /** Census choice, as in the run options. */
  census?: RunOptions['census']
  /** Zones to show; by default the three most populous. */
  zids?: number[]
}

export interface PreviewResult {
  zones: { zid: number; id: string; values: number[] }[]
  source: string
}

const previewCache = new Map<string, string>()
let previewSeq = 0

/**
 * A variable's values in a few zones, computed the way a run would (same census, allocation and weights), but
 * fetching only the counties those zones touch. Responses are cached, so the full run reuses them.
 */
export async function previewDef(input: PreviewInput): Promise<PreviewResult> {
  const { key } = input
  const plan = runPlan(await loadReleases(), input.year, { census: input.census ?? 'last', pep: false })
  const census = plan.census
  const def = defForYear(input.def, census, input.year, plan.acs)
  if (!def) throw new Error(`This table is from the ${input.def.census ?? 2020} census; the run uses ${census} blocks.`)
  const g = await prepareGeography(input.geoKey, input.bbox, { census })
  const bt = blocksTable(census)
  const zids = input.zids?.length
    ? input.zids
    : (await query(`SELECT _zid FROM ${zoneStatsTable(census)} ORDER BY pop DESC, _zid LIMIT 3`)).map((r) => num(r._zid))
  if (!zids.length) return { zones: [], source: '' }
  const c5 = new Set((await query(`SELECT DISTINCT county5 FROM ${bt} WHERE _zid IN (${zids.join(',')})`)).map((r) => String(r.county5)))
  const counties = g.counties.filter((c) => c5.has(c.state + c.county))
  const acs = def.dataset === 'acs5'
  if (acs && !plan.acs) throw new Error(`No ACS 5-year release covers ${input.year}.`)
  const rel = await loadReleases()
  const vintage = acs ? plan.acs! : census
  const lines = [...new Set([...input.lines, ...def.columns.flatMap((c) => c.terms.map((t) => t.v))])]
  const cacheKey = `${input.geoKey}|${def.dataset}|${vintage}|${counties.map((c) => c.state + c.county).join(',')}|${lines.join(',')}`
  let table = previewCache.get(cacheKey)
  // ACS tables published only by tract (all of them before 2013) are read and split by tract, as in a run.
  let tract = previewCache.get(`${cacheKey}|tract`) === 'yes'
  if (!table) {
    table = `pv_${def.dataset}_${++previewSeq}`
    if (!acs) {
      const recs = await fetchSmallArea(decPath(census), 'block', lines, counties, key)
      await tableFromRecords(table, 'geoid', recs, lines)
    } else {
      const empty = new Set<string>()
      tract = !acsHasBg(rel, vintage)
      if (!tract) {
        const recs = await fetchSmallArea(acsPath(vintage), 'block group', lines, counties, key, undefined, empty)
        tract = def.columns.flatMap((c) => c.terms.map((t) => t.v)).every((v) => empty.has(v))
        if (!tract) await tableFromRecords(table, 'bg', recs, lines)
      }
      if (tract) await tableFromRecords(table, 'bg', await fetchSmallArea(acsPath(vintage), 'tract', lines, counties, key), lines)
      previewCache.set(`${cacheKey}|tract`, tract ? 'yes' : 'no')
    }
    previewCache.set(cacheKey, table)
  }
  const names = await query(`SELECT _zid, ${q(input.idField)}::VARCHAR AS id FROM zones WHERE _zid IN (${zids.join(',')})`)
  const idOf = new Map(names.map((r) => [num(r._zid), String(r.id)]))
  let rows: Row[]
  if (acs) {
    const area = input.allocation === 'area'
    const acsGeo = plan.acsGeo!
    const cols: { households?: string; gq?: string } = {}
    let poly = ''
    let blk = bt
    if (area) poly = await prepareBlockGroups(input.geoKey, g.counties, acsGeo)
    else {
      blk = await blocksForAcs(input.geoKey, g.counties, census, acsGeo, () => {})
      const need = decWeights([def])
      if (need.has('households')) cols.households = householdsVar(census)
      if (need.has('gq')) cols.gq = groupQuartersVar(census)
      const vars = Object.values(cols)
      if (vars.length) {
        const wKey = `${input.geoKey}|w|${census}|${vars.join(',')}|${counties.map((c) => c.state + c.county).join(',')}`
        let t = previewCache.get(wKey)
        if (!t) {
          t = `pv_w_${++previewSeq}`
          await tableFromRecords(t, 'geoid', await fetchSmallArea(decPath(census), 'block', vars, counties, key), vars)
          previewCache.set(wKey, t)
        }
        await exec(`CREATE OR REPLACE VIEW pv_dec AS SELECT * FROM ${t}`)
      }
    }
    if (!Object.keys(cols).length) await exec(`CREATE OR REPLACE VIEW pv_dec AS SELECT ''::VARCHAR AS geoid WHERE false`)
    await buildShares('pv_', blk, 'pv_dec', cols, area, poly, zids, tract ? 'tract' : 'bg')
    rows = await query(`SELECT zb._zid${def.columns.map((c, i) => `, sum(zb.s_${wOf(c, def)} * ${termSql('a', c)})::DOUBLE AS c${i}`).join('')}
      FROM pv_zb zb JOIN ${table} a ON a.bg = zb.bg GROUP BY zb._zid`)
  } else {
    rows = await query(`SELECT b._zid${def.columns.map((c, i) => `, sum(${termSql('d', c)})::DOUBLE AS c${i}`).join('')}
      FROM ${bt} b JOIN ${table} d ON d.geoid = b.geoid WHERE b._zid IN (${zids.join(',')}) GROUP BY b._zid`)
  }
  const byZ = new Map(rows.map((r) => [num(r._zid), r]))
  return {
    zones: zids.map((z) => ({ zid: z, id: idOf.get(z) ?? String(z), values: def.columns.map((_, i) => num(byZ.get(z)?.[`c${i}`])) })),
    source: acs
      ? `ACS ${vintage - 4}–${vintage}${tract ? ' tracts' : ''}, ${input.allocation === 'area' ? 'area-weighted' : `split by ${census} ${def.weight}`}${def !== input.def && input.def.dataset === 'dec' ? ` (${input.year} is not a census year)` : ''}`
      : `${census} Census blocks`,
  }
}

// ---------------------------------------------------------------- Run

export async function run(input: RunInput, progress: Progress = () => {}): Promise<RunResult> {
  const t0 = performance.now()
  const notes: string[] = []
  const { key } = input
  const options: RunOptions = { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last', ...(input.options as Partial<RunOptions> | undefined) }
  const rel = await loadReleases()
  const plan = runPlan(rel, input.year, options)
  const census = plan.census
  const names = input.defs.flatMap((d) => d.columns.map((c) => c.name))
  const dup = names.find((n, i) => names.indexOf(n) !== i)
  if (dup) throw new Error(`Two selected variables both write a column named ${dup}. Rename one in the builder.`)

  // Decennial definitions in this census's codes; ACS only when a release with block groups covers the year.
  const defs: VariableDef[] = []
  for (const d of input.defs) {
    if (d.dataset === 'acs5' && !plan.acs) {
      notes.push(`${d.label}: skipped; no ACS 5-year release covers ${input.year}.`)
      continue
    }
    const r = defForYear(d, census, input.year, plan.acs)
    if (!r) {
      notes.push(`${d.label}: skipped; it was built from the ${d.census ?? 2020} census and this run uses ${census} blocks. Rebuild it for ${census}.`)
      continue
    }
    defs.push(r)
  }
  const decDefs = defs.filter((d) => d.dataset === 'dec')
  const acsDefs = defs.filter((d) => d.dataset === 'acs5')
  const tigerDefs = defs.filter((d) => d.dataset === 'tiger')
  const ncesDefs = defs.filter((d) => d.dataset === 'nces')
  if ((decDefs.length || acsDefs.length) && !key) throw new Error('A Census API key is needed for the selected Decennial and ACS variables.')

  // 1–2. Counties and blocks of the census used (usually already read when the zones were loaded).
  const g = await prepareGeography(input.geoKey, input.bbox, { census, progress })
  await showBlocks(census)
  const counties = g.counties
  const bt = blocksTable(census)
  const area = options.allocation === 'area' && acsDefs.length > 0
  const acsGeo = plan.acsGeo
  let poly = ''
  let acsBlocks = bt
  if (acsDefs.length && acsGeo) {
    if (area) poly = await prepareBlockGroups(input.geoKey, counties, acsGeo, progress)
    else acsBlocks = await blocksForAcs(input.geoKey, counties, census, acsGeo, progress)
  }

  // 3. Census API data.
  const vintages: RunResult['vintages'] = { census }
  const decVars = new Set(decDefs.flatMap((d) => d.columns.flatMap((c) => c.terms.map((t) => t.v))))
  const needW = area ? new Set<Weight>() : decWeights(acsDefs)
  const hhVar = householdsVar(census)
  const gqVar = groupQuartersVar(census)
  if (needW.has('households') && key) decVars.add(hhVar)
  if (needW.has('gq') && key) decVars.add(gqVar)
  const acsVars = new Set(acsDefs.flatMap((d) => d.columns.flatMap((c) => c.terms.map((t) => t.v))))
  const moeDefs = acsDefs.filter((d) => options.moe || d.moe)
  for (const d of moeDefs) for (const c of d.columns) for (const t of c.terms) acsVars.add(moeVar(t.v))

  // Table totals (line 1): for the parts check of complete definitions, and as the denominator of shares.
  const totals = new Map<string, string>()
  for (const d of [...acsDefs, ...decDefs]) {
    if (!/^[A-Z]+\d+[A-Z]?$/.test(d.table)) continue
    const tot = lineVar(d.dataset as 'acs5' | 'dec', census, d.table, 1)
    const usesTotal = d.columns.some((c) => c.terms.some((t) => t.v === tot))
    const allPositive = d.columns.every((c) => c.terms.every((t) => t.sign !== -1))
    const check = d.complete && d.columns.length > 1 && !usesTotal && allPositive
    if (check || d.shares) {
      totals.set(d.id, tot)
      if (d.dataset === 'acs5') acsVars.add(tot)
      else decVars.add(tot)
    }
  }

  if (decVars.size) {
    vintages.dec = census
    const stage = `Decennial ${census} blocks`
    progress(stage, `0 of ${counties.length} counties`)
    const dec = await fetchSmallArea(decPath(census), 'block', [...decVars], counties, key, (d, n) => progress(stage, `${d} of ${n} requests`))
    await tableFromRecords('dec_wide', 'geoid', dec, [...decVars])
  } else {
    await exec(`CREATE OR REPLACE TABLE dec_wide AS SELECT ''::VARCHAR AS geoid WHERE false`)
  }

  // ACS by block group where the API has it; tables it publishes only by tract (every table before 2013) by tract.
  const hasBg = plan.acs ? acsHasBg(rel, plan.acs) : false
  const tractDefs = new Set<VariableDef>()
  const estVars = (d: VariableDef) => d.columns.flatMap((c) => c.terms.map((t) => t.v))
  const varsOf = (ds: VariableDef[]) => {
    const v = new Set(ds.flatMap(estVars))
    for (const d of ds) {
      if (moeDefs.includes(d)) for (const x of estVars(d)) v.add(moeVar(x))
      if (totals.has(d.id)) v.add(totals.get(d.id)!)
    }
    return v
  }
  const emptyTable = (t: string) => exec(`CREATE OR REPLACE TABLE ${t} AS SELECT ''::VARCHAR AS bg WHERE false`)
  if (acsVars.size && plan.acs) {
    vintages.acs = plan.acs
    if (plan.acs < input.year) notes.push(`ACS ${input.year} is not on the API yet; using ${plan.acs - 4}–${plan.acs}.`)
    if (hasBg) {
      const stage = `ACS ${plan.acs - 4}–${plan.acs} block groups`
      progress(stage, `0 of ${counties.length} counties`)
      const empty = new Set<string>()
      const acs = await fetchSmallArea(acsPath(plan.acs), 'block group', [...acsVars], counties, key, (d, n) => progress(stage, `${d} of ${n} requests`), empty)
      await tableFromRecords('acs_wide', 'bg', acs, [...acsVars])
      for (const d of acsDefs) if (estVars(d).every((v) => empty.has(v))) tractDefs.add(d)
    } else {
      await emptyTable('acs_wide')
      for (const d of acsDefs) tractDefs.add(d)
    }
    if (tractDefs.size) {
      const tv = [...varsOf([...tractDefs])]
      const stage = `ACS ${plan.acs - 4}–${plan.acs} tracts`
      progress(stage, `0 of ${counties.length} counties`)
      const recs = await fetchSmallArea(acsPath(plan.acs), 'tract', tv, counties, key, (d, n) => progress(stage, `${d} of ${n} requests`))
      await tableFromRecords('acs_tr', 'bg', recs, tv)
      notes.push(
        hasBg
          ? `${[...new Set([...tractDefs].map((d) => d.table))].join(', ')}: published by tract only in ACS ${plan.acs}, so tract estimates were split to blocks.`
          : `ACS ${plan.acs} has no block groups on the API, so every ACS table was read by tract and split to blocks.`,
      )
    } else await emptyTable('acs_tr')
    if (!area && acsGeo !== census)
      notes.push(`ACS ${plan.acs} is published for ${acsGeo} geography; it was split by ${census} blocks, each placed in the ${acsGeo} block group (and tract) that holds its internal point.`)
  } else {
    await emptyTable('acs_wide')
    await emptyTable('acs_tr')
  }
  if (census !== lastCensus(rel, input.year)) notes.push(`Blocks and Decennial counts are from the ${census} census, chosen instead of the last census before ${input.year} (${lastCensus(rel, input.year)}).`)

  // Population Estimates: Decennial and block counts brought from the census (April 1) to the target year, per county.
  const wantScale = decDefs.length + tigerDefs.length > 0 && options.pep && input.year > census
  const scaled = wantScale && !!plan.pepYear
  if (wantScale && !plan.pepYear) notes.push(`No Population Estimates bring ${census} counts to ${input.year}; they were not scaled.`)
  if (options.pep && decDefs.length + tigerDefs.length > 0 && input.year < census) notes.push(`${census} counts are later than ${input.year}; Population Estimates only scale forward, so they were not scaled.`)
  await exec(`CREATE OR REPLACE TABLE pep_f AS SELECT ''::VARCHAR AS county5, 1::DOUBLE AS f WHERE false`)
  let didScale = false
  if (scaled) {
    if (!key) notes.push(`Population Estimates need a Census key; ${census} counts were not scaled.`)
    else {
      progress('Population Estimates', `county growth since ${census}`)
      try {
        // The newest vintage is probed from the target year down, in case the API catalog lags a release.
        const pep = await pepFactors(counties, census, input.year, key)
        await tableFromJson('pep_j', [...pep.factors].map(([county5, f]) => ({ county5, f })))
        await exec(`CREATE OR REPLACE TABLE pep_f AS SELECT county5::VARCHAR AS county5, f::DOUBLE AS f FROM pep_j`)
        vintages.pep = `Vintage ${pep.vintage}, July ${pep.year}`
        didScale = true
        const missing = counties.filter((c) => !pep.factors.has(c.state + c.county))
        if (missing.length) notes.push(`Population Estimates had no row for ${missing.map((c) => c.name).join(', ')}; counts there stay at ${census}.`)
      } catch (e) {
        if (e instanceof KeyError) throw e
        notes.push(`Population Estimates could not be read (${(e as Error).message}); ${census} counts were not scaled.`)
      }
    }
  }
  const pepMul = didScale ? ' * coalesce(pf.f, 1)' : ''

  // 4. How each block group's estimates are shared among zones: s_<weight> per (zone, block group).
  const decCols = new Set((await query(`DESCRIBE dec_wide`)).map((r) => String(r.column_name)))
  if (needW.has('households') && !decCols.has(hhVar)) notes.push(`Households weights fell back to ${census} housing units.`)
  if (needW.has('gq') && !decCols.has(gqVar)) notes.push(`Group-quarters weights fell back to ${census} population.`)
  if (area) progress('Overlaying zones on block groups')
  const wCols = { households: decCols.has(hhVar) ? hhVar : undefined, gq: decCols.has(gqVar) ? gqVar : undefined }
  await buildShares('', acsBlocks, 'dec_wide', wCols, area, poly)
  if (tractDefs.size) await buildShares('t_', acsBlocks, 'dec_wide', wCols, area, poly, undefined, 'tract')
  /** Shares, weights and estimates of the level (block group or tract) a definition is read at. */
  const lv = (d: VariableDef) => (tractDefs.has(d) ? { p: 't_', data: 'acs_tr', from: 'azt' } : { p: '', data: 'acs_wide', from: 'az' })

  // 5. Block-level sources (Decennial, TIGERweb): one value per block, summed by internal point.
  const blockCols: { c: OutColumn; d: VariableDef; sql: string }[] = []
  for (const d of [...decDefs, ...tigerDefs]) {
    for (const c of d.columns) {
      const sql =
        d.dataset === 'dec'
          ? termSql('d', c)
          : '(' + c.terms.map((t) => `${t.sign === -1 ? '-' : ''}b.${TIGER_FIELD[t.v] ?? 'pop'}`).join(' + ') + ')'
      blockCols.push({ c, d, sql: `${sql}${pepMul}` })
    }
  }
  const decTotals = [...totals].filter(([id]) => decDefs.some((d) => d.id === id)).map(([id, v]) => ({ id, name: `__total_${id}`, sql: `coalesce(d.${q(v)}, 0)${pepMul}` }))
  const blockSel = [...blockCols.map((x) => `${x.sql}::DOUBLE AS ${q(x.c.name)}`), ...decTotals.map((p) => `${p.sql}::DOUBLE AS ${q(p.name)}`)]
  await exec(`CREATE OR REPLACE TABLE block_out AS
    SELECT b.geoid, b.bg, b._zid${blockSel.length ? ', ' + blockSel.join(', ') : ''}
    FROM ${bt} b LEFT JOIN dec_wide d ON d.geoid = b.geoid ${didScale ? 'LEFT JOIN pep_f pf ON pf.county5 = b.county5' : ''}`)

  // 6. ACS: estimate × each zone's share of the block group (or tract).
  const acsCols = acsDefs.flatMap((d) => d.columns.map((c) => ({ c, d })))
  const acsTotals = [...totals].filter(([id]) => acsDefs.some((d) => d.id === id)).map(([id, v]) => ({ id, name: `__total_${id}`, v, d: acsDefs.find((x) => x.id === id)! }))
  const extras: ExtraColumn[] = []
  for (const tract of [false, true]) {
    const sel: string[] = []
    for (const { c, d } of acsCols) {
      if (tractDefs.has(d) !== tract) continue
      sel.push(`sum(zb.s_${wOf(c, d)} * ${termSql('a', c)}) AS ${q(c.name)}`)
      if (moeDefs.includes(d)) {
        const m = `${c.name}_M`
        sel.push(`sqrt(sum(pow(zb.s_${wOf(c, d)} * ${moeSql('a', c)}, 2))) AS ${q(m)}`)
        extras.push({ name: m, of: c.name, kind: 'moe', label: `Margin of error (90%): ${c.label}`, def: d.id })
      }
    }
    for (const t of acsTotals) if (tractDefs.has(t.d) === tract) sel.push(`sum(zb.s_${t.d.weight} * coalesce(a.${q(t.v)}, 0)) AS ${q(t.name)}`)
    const [zb, data, out] = tract ? ['t_zb', 'acs_tr', 'acs_zone_t'] : ['zb', 'acs_wide', 'acs_zone']
    if (tract && !tractDefs.size) await exec(`CREATE OR REPLACE TABLE ${out} AS SELECT NULL::INTEGER AS _zid WHERE false`)
    else await exec(`CREATE OR REPLACE TABLE ${out} AS SELECT zb._zid${sel.length ? ', ' + sel.join(', ') : ''} FROM ${zb} zb JOIN ${data} a ON a.bg = zb.bg GROUP BY zb._zid`)
  }

  // 7. Points (schools, colleges), counted where they are.
  let schoolCount = 0
  const points: RunResult['points'] = []
  const ptTables: { table: string; defs: VariableDef[] }[] = []
  const byLayer = new Map<string, VariableDef[]>()
  for (const d of ncesDefs) byLayer.set(d.table, [...(byLayer.get(d.table) ?? []), d])
  let li = 0
  for (const [layer, ds] of byLayer) {
    let pts: School[]
    let label: string
    if (layer === 'EDGE_ADMINDATA_PUBLICSCH') {
      const spring = schoolYearFor(input.year)
      vintages.nces = schoolYearLabel(spring)
      label = `NCES public schools ${vintages.nces}`
      if (spring > input.year) notes.push(`NCES public schools start with ${vintages.nces} on the NCES service; that school year was used for ${input.year}.`)
      progress(label)
      pts = await publicSchools(spring, input.bbox)
      schoolCount = pts.length
    } else {
      const kind: PointLayer = layer.includes('PRIVATE') ? 'private' : 'college'
      const spring = pointLayerYear(kind, input.year)
      vintages[kind] = schoolYearLabel(spring)
      label = `${pointLayerName(kind)} ${vintages[kind]}`
      if (spring > input.year) notes.push(`${pointLayerName(kind)} start with ${vintages[kind]} on the NCES service; that year was used for ${input.year}.`)
      progress(label)
      pts = await layerPoints(kind, spring, input.bbox)
    }
    const fields = [...new Set(ds.flatMap((d) => d.columns.flatMap((c) => c.terms.map((t) => t.v))))]
    const table = `pts_${li++}`
    const blank = { NCESSCH: '', lon: 0, lat: 0, ...Object.fromEntries(fields.map((f) => [f, 0])) }
    await tableFromJson(`${table}_raw`, pts.length ? pts.map((p) => ({ ...blank, ...p })) : [blank])
    await exec(`CREATE OR REPLACE TABLE ${table} AS
      SELECT s.*, z._zid FROM (SELECT *, ST_Point(lon, lat) AS pt FROM ${table}_raw ${pts.length ? '' : 'WHERE false'}) s
      LEFT JOIN zones z ON ST_Intersects(z.geom, s.pt)
      QUALIFY row_number() OVER (PARTITION BY s.NCESSCH ORDER BY z._zid) = 1`)
    await exec(`DROP TABLE ${table}_raw`)
    ptTables.push({ table, defs: ds })
    points.push({ layer: label, n: pts.length })
  }

  // 8. Zone totals.
  progress('Summing to zones')
  const blockNames = [...blockCols.map((x) => x.c.name), ...decTotals.map((p) => p.name)]
  const keep = input.keepFields.filter((f) => f !== input.idField).map((f) => `z.${q(f)}`)
  const ptJoins = ptTables.map(({ table, defs: ds }, i) => {
    const sel = ds.flatMap((d) => d.columns.map((c) => `sum(${termSql('s', c)})::DOUBLE AS ${q(c.name)}`))
    return { alias: `p${i}`, cols: ds.flatMap((d) => d.columns.map((c) => c.name)), sql: `LEFT JOIN (SELECT _zid, ${sel.join(', ')} FROM ${table} s WHERE _zid IS NOT NULL GROUP BY _zid) p${i} ON p${i}._zid = z._zid` }
  })
  // Output order follows the selection; the hidden totals go last and are dropped after the checks.
  const order: { name: string; from: string }[] = []
  for (const d of defs) {
    const from = d.dataset === 'acs5' ? lv(d).from : d.dataset === 'nces' ? ptJoins[ptTables.findIndex((p) => p.defs.includes(d))].alias : 'bo'
    for (const c of d.columns) {
      order.push({ name: c.name, from })
      if (d.dataset === 'acs5' && moeDefs.includes(d)) order.push({ name: `${c.name}_M`, from })
    }
  }
  for (const n of [...decTotals.map((t) => t.name)]) order.push({ name: n, from: 'bo' })
  for (const t of acsTotals) order.push({ name: t.name, from: lv(t.d).from })
  await exec(`CREATE OR REPLACE TABLE result AS
    SELECT z._zid, z.${q(input.idField)} AS ${q(input.idField)}${keep.length ? ', ' + keep.join(', ') : ''}
      ${order.map((o) => `, coalesce(${o.from}.${q(o.name)}, 0)::DOUBLE AS ${q(o.name)}`).join('')},
      z.geom
    FROM zones z
    LEFT JOIN (SELECT _zid${blockNames.map((n) => `, sum(${q(n)}) AS ${q(n)}`).join('')} FROM block_out WHERE _zid IS NOT NULL GROUP BY _zid) bo ON bo._zid = z._zid
    LEFT JOIN acs_zone az ON az._zid = z._zid
    LEFT JOIN acs_zone_t azt ON azt._zid = z._zid
    ${ptJoins.map((p) => p.sql).join('\n')}
    ORDER BY z._zid`)

  // 9. Quality checks.
  progress('Checking totals')
  const columns: ColumnQa[] = []
  if (blockCols.length) {
    const [zs] = await query(`SELECT ${blockCols.map((x) => `(sum(${q(x.c.name)}) FILTER (WHERE _zid IS NOT NULL))::DOUBLE AS ${q('z_' + x.c.name)}, sum(${q(x.c.name)})::DOUBLE AS ${q('r_' + x.c.name)}`).join(', ')} FROM block_out`)
    for (const { c, d } of blockCols) columns.push({ name: c.name, label: c.label, dataset: d.dataset, zones: num(zs['z_' + c.name]), region: num(zs['r_' + c.name]), unallocated: 0 })
  }
  if (acsCols.length) {
    const [zs] = await query(`SELECT ${acsCols.map(({ c }) => `sum(${q(c.name)})::DOUBLE AS ${q('z_' + c.name)}`).join(', ')} FROM result`)
    const rs: Row = {}
    const unalloc: Row = {}
    for (const tract of [false, true]) {
      const cs = acsCols.filter(({ d }) => tractDefs.has(d) === tract)
      if (!cs.length) continue
      const { p, data } = lv(cs[0].d)
      Object.assign(rs, (await query(`SELECT ${cs.map(({ c }) => `sum(${termSql('a', c)})::DOUBLE AS ${q('r_' + c.name)}`).join(', ')} FROM ${data} a`))[0])
      if (area) continue
      Object.assign(
        unalloc,
        (await query(`SELECT ${cs
          .map(({ c, d }) => {
            const w = wOf(c, d)
            const none = FALLBACK[w].map((f) => `coalesce(gw.w_${f}, 0) = 0`).join(' AND ')
            return `sum(CASE WHEN ${none} THEN ${termSql('a', c)} ELSE 0 END)::DOUBLE AS ${q('u_' + c.name)},
              sum(CASE WHEN coalesce(gw.w_${w}, 0) = 0 AND NOT (${none}) THEN ${termSql('a', c)} ELSE 0 END)::DOUBLE AS ${q('f_' + c.name)}`
          })
          .join(', ')}
          FROM ${data} a LEFT JOIN ${p}bg_w gw ON gw.bg = a.bg`))[0],
      )
    }
    if (!area)
      for (const { c, d } of acsCols) {
        const f = num(unalloc['f_' + c.name])
        const r = num(rs['r_' + c.name])
        const w = wOf(c, d)
        if (r > 0 && f / r > 0.005)
          notes.push(`${c.name}: ${Math.round(f).toLocaleString()} (${((100 * f) / r).toFixed(1)}%) sits in ${tractDefs.has(d) ? 'tracts' : 'block groups'} with no ${census} ${w === 'gq' ? 'group quarters' : w === 'households' ? 'households' : w}, so it was split by ${FALLBACK[w].slice(1).join(' or ')} there.`)
      }
    for (const { c, d } of acsCols) columns.push({ name: c.name, label: c.label, dataset: d.dataset, zones: num(zs['z_' + c.name]), region: num(rs['r_' + c.name]), unallocated: num(unalloc['u_' + c.name]) })
  }
  for (const { table, defs: ds } of ptTables) {
    const cs = ds.flatMap((d) => d.columns.map((c) => ({ c, d })))
    const [ss] = await query(`SELECT ${cs.map(({ c }) => `(sum(${termSql('s', c)}) FILTER (WHERE _zid IS NOT NULL))::DOUBLE AS ${q('z_' + c.name)}, sum(${termSql('s', c)})::DOUBLE AS ${q('r_' + c.name)}`).join(', ')} FROM ${table} s`)
    for (const { c, d } of cs) columns.push({ name: c.name, label: c.label, dataset: d.dataset, zones: num(ss['z_' + c.name]), region: num(ss['r_' + c.name]), unallocated: 0 })
  }
  // Keep QA rows in output order.
  const pos = new Map(order.map((o, i) => [o.name, i]))
  columns.sort((a, b) => (pos.get(a.name) ?? 0) - (pos.get(b.name) ?? 0))

  const parts: PartsCheck[] = []
  for (const d of defs) {
    if (!totals.has(d.id) || !d.complete || d.columns.length < 2) continue
    const tn = q(`__total_${d.id}`)
    const usesTotal = d.columns.some((c) => c.terms.some((t) => t.v === totals.get(d.id)))
    if (usesTotal || d.columns.some((c) => c.terms.some((t) => t.sign === -1))) continue
    const sum = d.columns.map((c) => q(c.name)).join(' + ')
    const [r] = await query(`SELECT count(*) AS n, count(*) FILTER (WHERE abs((${sum}) - ${tn}) <= greatest(0.5, 0.001 * ${tn})) AS ok,
        max(abs((${sum}) - ${tn})) AS maxdiff FROM result`)
    parts.push({ def: d.id, label: d.label, zones: num(r.n), zonesOk: num(r.ok), maxDiff: num(r.maxdiff) })
  }

  // 10. Shares of the table total, from the zone sums (not averaged shares).
  for (const d of defs) {
    if (!d.shares || !totals.has(d.id)) continue
    const tot = totals.get(d.id)!
    const tn = q(`__total_${d.id}`)
    for (const c of d.columns) {
      if (c.terms.length === 1 && c.terms[0].v === tot) continue
      const n = `${c.name}_SH`
      await exec(`ALTER TABLE result ADD COLUMN ${q(n)} DOUBLE; UPDATE result SET ${q(n)} = round(${q(c.name)} / nullif(${tn}, 0), 4)`)
      extras.push({ name: n, of: c.name, kind: 'share', label: `Share of ${d.table} total: ${c.label}`, def: d.id })
    }
  }
  // Derived columns (indexes and rates) from each definition's own zone sums.
  for (const d of defs) {
    for (const f of d.derived ?? []) {
      const expr = f.expr.replace(/\{(\d+)\}/g, (_, i) => q(d.columns[Number(i)]?.name ?? '__missing'))
      await exec(`ALTER TABLE result ADD COLUMN ${q(f.name)} DOUBLE; UPDATE result SET ${q(f.name)} = round((${expr})::DOUBLE, 4)`)
      extras.push({ name: f.name, of: d.columns[0]?.name ?? '', kind: 'derived', label: f.label, def: d.id, formula: f.expr.replace(/\{(\d+)\}/g, (_, i) => d.columns[Number(i)]?.name ?? '?') })
    }
  }
  const hidden = [...decTotals.map((t) => t.name), ...acsTotals.map((t) => t.name)]
  for (const h of hidden) await exec(`ALTER TABLE result DROP COLUMN ${q(h)}`)
  // Put each share column right after its count.
  if (extras.some((e) => e.kind === 'share')) {
    const desc = (await query(`DESCRIBE result`)).map((r) => String(r.column_name))
    const share = new Map(extras.filter((e) => e.kind === 'share').map((e) => [e.of, e.name]))
    const ordered = desc.filter((n) => ![...share.values()].includes(n)).flatMap((n) => (share.has(n) ? [n, share.get(n)!] : [n]))
    await exec(`CREATE OR REPLACE TABLE result AS SELECT ${ordered.map(q).join(', ')} FROM result ORDER BY _zid`)
  }

  // 11. Whole numbers: bucket rounding keeps each column's regional total.
  if (options.integerize) {
    progress('Rounding to whole numbers')
    for (const c of columns) {
      const n = q(c.name)
      await exec(`UPDATE result SET ${n} = r.v FROM (
          SELECT _zid, floor(${n}) + CASE WHEN row_number() OVER (ORDER BY ${n} - floor(${n}) DESC, _zid)
            <= round(sum(${n}) OVER ()) - sum(floor(${n})) OVER () THEN 1 ELSE 0 END AS v FROM result) r
        WHERE r._zid = result._zid`)
    }
  }

  const [nz] = await query(`SELECT count(*) AS n FROM zones WHERE _zid NOT IN (SELECT DISTINCT _zid FROM ${bt} WHERE _zid IS NOT NULL)`)
  if (num(nz.n)) notes.push(`${num(nz.n)} zones contain no block internal point, so they get zeros for block-based variables.`)
  if (area) notes.push('ACS estimates were split by each zone’s share of block-group area, so people may be placed in parks, water and industrial land.')

  return {
    census,
    counties,
    blocks: g.blocks,
    blocksInZones: g.blocksInZones,
    schools: schoolCount,
    points,
    zonesWithoutBlocks: num(nz.n),
    vintages,
    allocation: area ? 'area' : 'block',
    integerized: options.integerize,
    columns,
    extras,
    parts,
    notes,
    ms: Math.round(performance.now() - t0),
  }
}

/** Result rows for the table view (no geometry). */
export async function resultRows(limit = 200, orderBy?: string): Promise<Row[]> {
  return query(`SELECT * EXCLUDE (geom, _zid) FROM result ${orderBy ? `ORDER BY ${q(orderBy)} DESC` : ''} LIMIT ${limit}`)
}
