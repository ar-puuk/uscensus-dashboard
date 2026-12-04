import { acsPath, DEC_PATH, fetchSmallArea, latestAcsYear, pepFactors } from './census'
import { exec, ident, query, tableFromJson, type Row } from './db'
import { KeyError, pool } from './fetcher'
import { layerPoints, pointLayerName, pointLayerYear, publicSchools, schoolYearFor, schoolYearLabel, type PointLayer, type School } from './nces'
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
  counties: CountyRef[]
  blocks: number
  blocksInZones: number
  schools: number
  /** Points counted per location layer (private schools, colleges). */
  points: { layer: string; n: number }[]
  zonesWithoutBlocks: number
  vintages: { acs?: number; dec?: number; nces?: string; pep?: string; private?: string; college?: string }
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
const WEIGHTS: Weight[] = ['households', 'population', 'housing', 'area']

// ---------------------------------------------------------------- Geography (read once per upload)

export interface Geography {
  counties: CountyRef[]
  blocks: number
  blocksInZones: number
  ms: number
}

let geo: { key: string; promise: Promise<Geography>; progress: Progress } | null = null
let bgPolys: { key: string; promise: Promise<number> } | null = null

/**
 * Counties the zones cover and every 2020 block in them, matched to zones by internal point (table `blocks`).
 * Started as soon as zones are loaded, so the first run does not wait for it; concurrent callers share one fetch.
 */
export function prepareGeography(key: string, bbox: RunInput['bbox'], progress: Progress = () => {}): Promise<Geography> {
  if (geo?.key === key) {
    geo.progress = progress
    return geo.promise
  }
  const state = { key, progress, promise: null as unknown as Promise<Geography> }
  const say: Progress = (s, d) => state.progress(s, d)
  state.promise = readGeography(bbox, say).catch((e) => {
    if (geo === state) geo = null
    throw e
  })
  geo = state
  bgPolys = null
  return state.promise
}

/** True once the geography for these zones is ready (no fetch pending). */
export const geographyReady = async (key: string) => (geo?.key === key ? geo.promise.then(() => true, () => false) : false)

async function readGeography(bbox: RunInput['bbox'], progress: Progress): Promise<Geography> {
  const t0 = performance.now()
  progress('Finding counties', 'TIGERweb')
  const [h] = await query(`SELECT ST_AsGeoJSON(ST_SimplifyPreserveTopology(ST_ConvexHull(ST_Union_Agg(geom)), 0.001)) AS gj FROM zones`)
  const hullGeom = h?.gj ? JSON.parse(String(h.gj)) : null
  const candidates = await countiesFor(hullGeom?.type === 'Polygon' ? hullGeom.coordinates : null, bbox)
  // Keep counties that hold a real share of the zones; edge slivers from generalized outlines are dropped.
  await tableFromJson('county_c', candidates.map((c, i) => ({ i, gj: JSON.stringify(c.geometry ?? null) })))
  const overlap = await query(`WITH u AS (SELECT ST_Union_Agg(geom) AS g FROM zones)
    SELECT c.i, ST_Area(ST_Intersection(ST_MakeValid(ST_GeomFromGeoJSON(c.gj)), u.g)) / nullif(ST_Area(u.g), 0) AS share
    FROM county_c c, u WHERE c.gj <> 'null'`)
  const share = new Map(overlap.map((r) => [num(r.i), num(r.share)]))
  const counties = candidates.filter((_, i) => !share.size || (share.get(i) ?? 0) > 0.002).map(({ geometry: _g, ...c }) => c)
  if (!counties.length) throw new Error('No US counties intersect the zones. Check the layer’s coordinate system.')

  let doneCounties = 0
  progress('Reading 2020 blocks', `0 of ${counties.length} counties`)
  const blockLists = await pool(counties, 3, async (c) => {
    const pts = await blockPoints(c)
    progress('Reading 2020 blocks', `${++doneCounties} of ${counties.length} counties`)
    return pts
  })
  const blocks = blockLists.flat()
  await tableFromJson('blocks_raw', blocks.length ? blocks : [{ geoid: '', pop: 0, hu: 0, aland: 0, lon: 0, lat: 0 }])
  progress('Matching blocks to zones')
  await exec(`CREATE OR REPLACE TABLE blocks AS
    WITH b AS (SELECT geoid::VARCHAR AS geoid, pop::DOUBLE AS pop, hu::DOUBLE AS hu, aland::DOUBLE AS aland,
                 ST_Point(lon, lat) AS pt FROM blocks_raw WHERE geoid <> '')
    SELECT b.geoid, left(b.geoid, 12) AS bg, left(b.geoid, 5) AS county5, b.pop, b.hu, b.aland, b.pt, z._zid
    FROM b LEFT JOIN zones z ON ST_Intersects(z.geom, b.pt)
    QUALIFY row_number() OVER (PARTITION BY b.geoid ORDER BY z._zid) = 1`)
  await exec(`DROP TABLE blocks_raw`)
  await exec(`CREATE OR REPLACE TABLE zone_stats AS
    SELECT _zid, count(*) AS blocks, count(DISTINCT bg) AS bgs, mode(county5) AS county5, sum(pop) AS pop, sum(hu) AS hu
    FROM blocks WHERE _zid IS NOT NULL GROUP BY _zid`)
  const [bz] = await query(`SELECT count(*) AS n, count(_zid) AS inz FROM blocks`)
  return { counties, blocks: num(bz.n), blocksInZones: num(bz.inz), ms: Math.round(performance.now() - t0) }
}

/** 2020 block-group outlines for the zones' counties (table `bg_poly`), read on first use. */
export function prepareBlockGroups(key: string, counties: CountyRef[], progress: Progress = () => {}): Promise<number> {
  if (bgPolys?.key === key) return bgPolys.promise
  const state = {
    key,
    promise: (async () => {
      let done = 0
      progress('Reading block-group outlines', `0 of ${counties.length} counties`)
      const lists = await pool(counties, 3, async (c) => {
        const f = await blockGroupPolygons(c)
        progress('Reading block-group outlines', `${++done} of ${counties.length} counties`)
        return f
      })
      const rows = lists.flat().map((f) => ({ bg: String(f.properties?.GEOID ?? ''), gj: JSON.stringify(f.geometry) }))
      await tableFromJson('bg_poly_j', rows.length ? rows : [{ bg: '', gj: 'null' }])
      await exec(`CREATE OR REPLACE TABLE bg_poly AS
        SELECT bg::VARCHAR AS bg, ST_MakeValid(ST_GeomFromGeoJSON(gj)) AS geom FROM bg_poly_j WHERE bg <> '' AND gj <> 'null'`)
      await exec(`DROP TABLE bg_poly_j`)
      const [r] = await query(`SELECT count(*) AS n FROM bg_poly`)
      return num(r.n)
    })().catch((e) => {
      if (bgPolys === state) bgPolys = null
      throw e
    }),
  }
  bgPolys = state
  return state.promise
}

/** Current geography, if it has been read for these zones. */
export async function currentGeography(key: string): Promise<Geography | null> {
  if (geo?.key !== key) return null
  return geo.promise.catch(() => null)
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
 * block-group weights it came from. Block-weighted uses 2020 block weights (households from `decTable` when it has
 * H9_001N, else housing units); area-weighted intersects zones with `bg_poly`.
 */
async function buildShares(p: string, decTable: string, hasDecHh: boolean, area: boolean, zids?: number[]) {
  const weightExpr: Record<Weight, string> = {
    households: hasDecHh ? 'coalesce(d."H9_001N", 0)' : 'b.hu',
    population: 'b.pop',
    housing: 'b.hu',
    area: 'b.aland',
  }
  const only = zids?.length ? `IN (${zids.join(',')})` : ''
  if (area) {
    await exec(`CREATE OR REPLACE TABLE ${p}zb AS
      WITH zz AS (SELECT _zid, ST_MakeValid(ST_ReducePrecision(geom, 1e-6)) AS g FROM zones ${only ? `WHERE _zid ${only}` : ''}),
           pp AS (SELECT bg, ST_MakeValid(ST_ReducePrecision(geom, 1e-6)) AS g FROM bg_poly),
           x AS (SELECT z._zid, p.bg, ST_Area(ST_Intersection(z.g, p.g)) / nullif(ST_Area(p.g), 0) AS s
                 FROM zz z JOIN pp p ON ST_Intersects(z.g, p.g))
      SELECT _zid, bg, ${WEIGHTS.map((w) => `s AS s_${w}`).join(', ')} FROM x WHERE s > 0`)
    return
  }
  await exec(`CREATE OR REPLACE TABLE ${p}block_w AS
    SELECT b.geoid, b.bg, b._zid, ${WEIGHTS.map((w) => `${weightExpr[w]}::DOUBLE AS w_${w}`).join(', ')}
    FROM blocks b LEFT JOIN ${decTable} d ON d.geoid = b.geoid`)
  await exec(`CREATE OR REPLACE TABLE ${p}bg_w AS SELECT bg, ${WEIGHTS.map((w) => `sum(w_${w}) AS w_${w}`).join(', ')} FROM ${p}block_w GROUP BY bg`)
  await exec(`CREATE OR REPLACE TABLE ${p}zb AS
    SELECT bw._zid, bw.bg, ${WEIGHTS.map((w) => `coalesce(sum(bw.w_${w}) / nullif(any_value(gw.w_${w}), 0), 0) AS s_${w}`).join(', ')}
    FROM ${p}block_w bw JOIN ${p}bg_w gw ON gw.bg = bw.bg WHERE bw._zid ${only || 'IS NOT NULL'} GROUP BY bw._zid, bw.bg`)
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
 * A variable's values in a few zones, computed the way a run would (same allocation and weights), but fetching only
 * the counties those zones touch. Responses are cached, so the full run reuses them.
 */
export async function previewDef(input: PreviewInput): Promise<PreviewResult> {
  const { def, key } = input
  const g = await prepareGeography(input.geoKey, input.bbox)
  const zids = input.zids?.length
    ? input.zids
    : (await query(`SELECT _zid FROM zone_stats ORDER BY pop DESC, _zid LIMIT 3`)).map((r) => num(r._zid))
  if (!zids.length) return { zones: [], source: '' }
  const c5 = new Set((await query(`SELECT DISTINCT county5 FROM blocks WHERE _zid IN (${zids.join(',')})`)).map((r) => String(r.county5)))
  const counties = g.counties.filter((c) => c5.has(c.state + c.county))
  const acs = def.dataset === 'acs5'
  const vintage = acs ? Math.min(input.year, await latestAcsYear(input.year)) : 2020
  const lines = [...new Set([...input.lines, ...def.columns.flatMap((c) => c.terms.map((t) => t.v))])]
  const cacheKey = `${input.geoKey}|${def.dataset}|${vintage}|${counties.map((c) => c.state + c.county).join(',')}|${lines.join(',')}`
  let table = previewCache.get(cacheKey)
  if (!table) {
    table = `pv_${def.dataset}_${++previewSeq}`
    const recs = await fetchSmallArea(acs ? acsPath(vintage) : DEC_PATH, acs ? 'block group' : 'block', lines, counties, key)
    await tableFromRecords(table, acs ? 'bg' : 'geoid', recs, lines)
    previewCache.set(cacheKey, table)
  }
  const names = await query(`SELECT _zid, ${q(input.idField)}::VARCHAR AS id FROM zones WHERE _zid IN (${zids.join(',')})`)
  const idOf = new Map(names.map((r) => [num(r._zid), String(r.id)]))
  let rows: Row[]
  if (acs) {
    const area = input.allocation === 'area'
    let hasHh = false
    if (area) await prepareBlockGroups(input.geoKey, g.counties)
    else if (def.weight === 'households') {
      const hhKey = `${input.geoKey}|hh|${counties.map((c) => c.state + c.county).join(',')}`
      let hh = previewCache.get(hhKey)
      if (!hh) {
        hh = `pv_hh_${++previewSeq}`
        await tableFromRecords(hh, 'geoid', await fetchSmallArea(DEC_PATH, 'block', ['H9_001N'], counties, key), ['H9_001N'])
        previewCache.set(hhKey, hh)
      }
      await exec(`CREATE OR REPLACE VIEW pv_dec AS SELECT * FROM ${hh}`)
      hasHh = true
    }
    if (!hasHh) await exec(`CREATE OR REPLACE VIEW pv_dec AS SELECT ''::VARCHAR AS geoid WHERE false`)
    await buildShares('pv_', 'pv_dec', hasHh, area, zids)
    rows = await query(`SELECT zb._zid${def.columns.map((c, i) => `, sum(zb.s_${def.weight} * ${termSql('a', c)})::DOUBLE AS c${i}`).join('')}
      FROM pv_zb zb JOIN ${table} a ON a.bg = zb.bg GROUP BY zb._zid`)
  } else {
    rows = await query(`SELECT b._zid${def.columns.map((c, i) => `, sum(${termSql('d', c)})::DOUBLE AS c${i}`).join('')}
      FROM blocks b JOIN ${table} d ON d.geoid = b.geoid WHERE b._zid IN (${zids.join(',')}) GROUP BY b._zid`)
  }
  const byZ = new Map(rows.map((r) => [num(r._zid), r]))
  return {
    zones: zids.map((z) => ({ zid: z, id: idOf.get(z) ?? String(z), values: def.columns.map((_, i) => num(byZ.get(z)?.[`c${i}`])) })),
    source: acs ? `ACS ${vintage - 4}–${vintage}, ${input.allocation === 'area' ? 'area-weighted' : `split by ${def.weight}`}` : '2020 Census blocks',
  }
}

// ---------------------------------------------------------------- Run

export async function run(input: RunInput, progress: Progress = () => {}): Promise<RunResult> {
  const t0 = performance.now()
  const notes: string[] = []
  const { defs, key, options } = input
  const decDefs = defs.filter((d) => d.dataset === 'dec2020')
  const acsDefs = defs.filter((d) => d.dataset === 'acs5')
  const tigerDefs = defs.filter((d) => d.dataset === 'tiger')
  const ncesDefs = defs.filter((d) => d.dataset === 'nces')
  const names = defs.flatMap((d) => d.columns.map((c) => c.name))
  const dup = names.find((n, i) => names.indexOf(n) !== i)
  if (dup) throw new Error(`Two selected variables both write a column named ${dup}. Rename one in the builder.`)
  if ((decDefs.length || acsDefs.length) && !key) throw new Error('A Census API key is needed for the selected Decennial and ACS variables.')

  // 1–2. Counties and blocks (usually already read when the zones were loaded).
  const g = await prepareGeography(input.geoKey, input.bbox, progress)
  const counties = g.counties
  const area = options.allocation === 'area' && acsDefs.length > 0
  if (area) await prepareBlockGroups(input.geoKey, counties, progress)

  // 3. Census API data.
  const vintages: RunResult['vintages'] = {}
  const decVars = new Set(decDefs.flatMap((d) => d.columns.flatMap((c) => c.terms.map((t) => t.v))))
  const needHh = !area && acsDefs.some((d) => d.weight === 'households')
  if (needHh && key) decVars.add('H9_001N')
  const acsVars = new Set(acsDefs.flatMap((d) => d.columns.flatMap((c) => c.terms.map((t) => t.v))))
  const moeDefs = acsDefs.filter((d) => options.moe || d.moe)
  for (const d of moeDefs) for (const c of d.columns) for (const t of c.terms) acsVars.add(moeVar(t.v))

  // Table totals (line _001): for the parts check of complete definitions, and as the denominator of shares.
  const totals = new Map<string, string>()
  for (const d of [...acsDefs, ...decDefs]) {
    if (!/^[A-Z]+\d+[A-Z]?$/.test(d.table)) continue
    const tot = `${d.table}_001${d.dataset === 'acs5' ? 'E' : 'N'}`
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
    vintages.dec = 2020
    progress('Decennial 2020 blocks', `0 of ${counties.length} counties`)
    const dec = await fetchSmallArea(DEC_PATH, 'block', [...decVars], counties, key, (d, n) => progress('Decennial 2020 blocks', `${d} of ${n} requests`))
    await tableFromRecords('dec_wide', 'geoid', dec, [...decVars])
  } else {
    await exec(`CREATE OR REPLACE TABLE dec_wide AS SELECT ''::VARCHAR AS geoid WHERE false`)
  }

  if (acsVars.size) {
    const latest = await latestAcsYear(input.year)
    vintages.acs = Math.min(input.year, latest)
    if (vintages.acs < input.year) notes.push(`ACS ${input.year} is not released yet; using ${vintages.acs - 4}–${vintages.acs}.`)
    const stage = `ACS ${vintages.acs - 4}–${vintages.acs} block groups`
    progress(stage, `0 of ${counties.length} counties`)
    const acs = await fetchSmallArea(acsPath(vintages.acs), 'block group', [...acsVars], counties, key, (d, n) => progress(stage, `${d} of ${n} requests`))
    await tableFromRecords('acs_wide', 'bg', acs, [...acsVars])
  } else {
    await exec(`CREATE OR REPLACE TABLE acs_wide AS SELECT ''::VARCHAR AS bg WHERE false`)
  }

  // Population Estimates: Decennial and block counts brought from April 2020 to the target year, per county.
  const scaled = decDefs.length + tigerDefs.length > 0 && options.pep && input.year > 2020
  await exec(`CREATE OR REPLACE TABLE pep_f AS SELECT ''::VARCHAR AS county5, 1::DOUBLE AS f WHERE false`)
  if (scaled) {
    if (!key) notes.push('Population Estimates need a Census key; 2020 counts were not scaled.')
    else {
      progress('Population Estimates', 'county growth since 2020')
      try {
        const pep = await pepFactors(counties, input.year, key)
        await tableFromJson('pep_j', [...pep.factors].map(([county5, f]) => ({ county5, f })))
        await exec(`CREATE OR REPLACE TABLE pep_f AS SELECT county5::VARCHAR AS county5, f::DOUBLE AS f FROM pep_j`)
        vintages.pep = `Vintage ${pep.vintage}, July ${pep.year}`
        const missing = counties.filter((c) => !pep.factors.has(c.state + c.county))
        if (missing.length) notes.push(`Population Estimates had no row for ${missing.map((c) => c.name).join(', ')}; counts there stay at 2020.`)
      } catch (e) {
        if (e instanceof KeyError) throw e
        notes.push(`Population Estimates could not be read (${(e as Error).message}); 2020 counts were not scaled.`)
      }
    }
  }
  const pepMul = scaled ? ' * coalesce(pf.f, 1)' : ''

  // 4. How each block group's estimates are shared among zones: s_<weight> per (zone, block group).
  const hasDecHh = (await query(`DESCRIBE dec_wide`)).some((r) => r.column_name === 'H9_001N')
  if (needHh && !hasDecHh) notes.push('Households weights fell back to 2020 housing units.')
  if (area) progress('Overlaying zones on block groups')
  await buildShares('', 'dec_wide', hasDecHh, area)

  // 5. Block-level sources (Decennial, TIGERweb): one value per block, summed by internal point.
  const blockCols: { c: OutColumn; d: VariableDef; sql: string }[] = []
  for (const d of [...decDefs, ...tigerDefs]) {
    for (const c of d.columns) {
      const sql =
        d.dataset === 'dec2020'
          ? termSql('d', c)
          : '(' + c.terms.map((t) => `${t.sign === -1 ? '-' : ''}b.${TIGER_FIELD[t.v] ?? 'pop'}`).join(' + ') + ')'
      blockCols.push({ c, d, sql: `${sql}${pepMul}` })
    }
  }
  const decTotals = [...totals].filter(([id]) => decDefs.some((d) => d.id === id)).map(([id, v]) => ({ id, name: `__total_${id}`, sql: `coalesce(d.${q(v)}, 0)${pepMul}` }))
  const blockSel = [...blockCols.map((x) => `${x.sql}::DOUBLE AS ${q(x.c.name)}`), ...decTotals.map((p) => `${p.sql}::DOUBLE AS ${q(p.name)}`)]
  await exec(`CREATE OR REPLACE TABLE block_out AS
    SELECT b.geoid, b.bg, b._zid${blockSel.length ? ', ' + blockSel.join(', ') : ''}
    FROM blocks b LEFT JOIN dec_wide d ON d.geoid = b.geoid ${scaled ? 'LEFT JOIN pep_f pf ON pf.county5 = b.county5' : ''}`)

  // 6. Block-group sources (ACS): estimate × each zone's share of the block group.
  const acsCols = acsDefs.flatMap((d) => d.columns.map((c) => ({ c, d })))
  const acsTotals = [...totals].filter(([id]) => acsDefs.some((d) => d.id === id)).map(([id, v]) => ({ id, name: `__total_${id}`, v }))
  const extras: ExtraColumn[] = []
  const acsSel: string[] = []
  for (const { c, d } of acsCols) {
    acsSel.push(`sum(zb.s_${d.weight} * ${termSql('a', c)}) AS ${q(c.name)}`)
    if (moeDefs.includes(d)) {
      const m = `${c.name}_M`
      acsSel.push(`sqrt(sum(pow(zb.s_${d.weight} * ${moeSql('a', c)}, 2))) AS ${q(m)}`)
      extras.push({ name: m, of: c.name, kind: 'moe', label: `Margin of error (90%): ${c.label}`, def: d.id })
    }
  }
  for (const t of acsTotals) {
    const d = acsDefs.find((x) => x.id === t.id)!
    acsSel.push(`sum(zb.s_${d.weight} * coalesce(a.${q(t.v)}, 0)) AS ${q(t.name)}`)
  }
  await exec(`CREATE OR REPLACE TABLE acs_zone AS
    SELECT zb._zid${acsSel.length ? ', ' + acsSel.join(', ') : ''} FROM zb JOIN acs_wide a ON a.bg = zb.bg GROUP BY zb._zid`)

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
      progress(label)
      pts = await publicSchools(spring, input.bbox)
      schoolCount = pts.length
    } else {
      const kind: PointLayer = layer.includes('PRIVATE') ? 'private' : 'college'
      const spring = pointLayerYear(kind, input.year)
      vintages[kind] = schoolYearLabel(spring)
      label = `${pointLayerName(kind)} ${vintages[kind]}`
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
    const from = d.dataset === 'acs5' ? 'az' : d.dataset === 'nces' ? ptJoins[ptTables.findIndex((p) => p.defs.includes(d))].alias : 'bo'
    for (const c of d.columns) {
      order.push({ name: c.name, from })
      if (d.dataset === 'acs5' && moeDefs.includes(d)) order.push({ name: `${c.name}_M`, from })
    }
  }
  for (const n of [...decTotals.map((t) => t.name)]) order.push({ name: n, from: 'bo' })
  for (const t of acsTotals) order.push({ name: t.name, from: 'az' })
  await exec(`CREATE OR REPLACE TABLE result AS
    SELECT z._zid, z.${q(input.idField)} AS ${q(input.idField)}${keep.length ? ', ' + keep.join(', ') : ''}
      ${order.map((o) => `, coalesce(${o.from}.${q(o.name)}, 0)::DOUBLE AS ${q(o.name)}`).join('')},
      z.geom
    FROM zones z
    LEFT JOIN (SELECT _zid${blockNames.map((n) => `, sum(${q(n)}) AS ${q(n)}`).join('')} FROM block_out WHERE _zid IS NOT NULL GROUP BY _zid) bo ON bo._zid = z._zid
    LEFT JOIN acs_zone az ON az._zid = z._zid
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
    const [rs] = await query(`SELECT ${acsCols.map(({ c }) => `sum(${termSql('a', c)})::DOUBLE AS ${q('r_' + c.name)}`).join(', ')} FROM acs_wide a`)
    const [zs] = await query(`SELECT ${acsCols.map(({ c }) => `sum(${q(c.name)})::DOUBLE AS ${q('z_' + c.name)}`).join(', ')} FROM result`)
    const unalloc: Row = area
      ? {}
      : (await query(`SELECT ${acsCols.map(({ c, d }) => `sum(CASE WHEN coalesce(gw.w_${d.weight}, 0) = 0 THEN ${termSql('a', c)} ELSE 0 END)::DOUBLE AS ${q('u_' + c.name)}`).join(', ')}
          FROM acs_wide a LEFT JOIN bg_w gw ON gw.bg = a.bg`))[0]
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

  const [nz] = await query(`SELECT count(*) AS n FROM zones WHERE _zid NOT IN (SELECT DISTINCT _zid FROM blocks WHERE _zid IS NOT NULL)`)
  if (num(nz.n)) notes.push(`${num(nz.n)} zones contain no block internal point, so they get zeros for block-based variables.`)
  if (area) notes.push('ACS estimates were split by each zone’s share of block-group area, so people may be placed in parks, water and industrial land.')

  return {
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
