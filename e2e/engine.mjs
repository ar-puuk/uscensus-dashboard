// Engine test without a Census key: TIGERweb and NCES are live; api.census.gov data calls are answered with
// synthetic, internally consistent numbers so the ACS, Decennial and Population Estimates paths run for real.
//   node e2e/engine.mjs   (dev server on :5199)
import { chromium } from 'playwright'
import fs from 'node:fs'
import path from 'node:path'
import { fakeCensus } from './fake-census.mjs'

const FAKE_KEY = 'a'.repeat(40)
const browser = await chromium.launch()
const page = await browser.newPage()
page.on('console', (m) => m.type() === 'error' && console.log('console', m.text().slice(0, 300)))

const census = await fakeCensus(page)

await page.goto('http://localhost:5199/')
await page.waitForFunction(() => window.__pipeline && window.__app?.engine === 'ready', null, { timeout: 120000 })
const b64 = fs.readFileSync(path.resolve(import.meta.dirname, 'fixtures/taz_slco_shp.zip')).toString('base64')

// 1. Geography in the background, then the ids the fake API needs.
const geo = await page.evaluate(async (b64) => {
  const bytes = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0))
  const s = await window.__zones.importZones([new File([bytes], 'taz_slco_shp.zip')])
  window.__s = s
  const g = await window.__pipeline.prepareGeography('t1', s.bbox, { census: 2020 })
  const ids = await window.__db.query(`SELECT geoid FROM blocks`)
  const ov = await window.__pipeline.findOverlaps()
  return { g, s: { count: s.count, bbox: s.bbox }, blocks: ids.map((r) => String(r.geoid)), overlaps: ov.length }
}, b64)
census.setBlocks(geo.blocks)
const bgs = [...new Set(geo.blocks.map((b) => b.slice(0, 12)))]
console.log('geography', geo.g.counties.map((c) => c.name), geo.g.blocks, 'blocks,', geo.g.blocksInZones, 'in zones,', bgs.length, 'BGs, overlaps', geo.overlaps)

async function runWith(options, ids, year = 2024) {
  return page.evaluate(async ({ options, ids, key, year }) => {
    const cat = window.__catalog
    const defs = cat.CATALOG.filter((d) => ids.includes(d.id))
    const res = await window.__pipeline.run({ defs, year, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 't1', options: { census: 'last', ...options } }, () => {})
    const cols = (await window.__db.query(`DESCRIBE result`)).map((r) => String(r.column_name))
    const sums = (await window.__db.query(`SELECT ${cols.filter((c) => !['TAZID', 'geom', '_zid'].includes(c)).map((c) => `sum("${c}")::DOUBLE AS "${c}", min("${c}")::DOUBLE AS "min_${c}", max("${c}")::DOUBLE AS "max_${c}", bool_and("${c}" = round("${c}")) AS "int_${c}"`).join(', ')} FROM result`))[0]
    return { res, cols, sums }
  }, { options, ids, key: FAKE_KEY, year })
}


// The builder's preview must give the same numbers as a full run for its three zones.
async function previewMatches(allocation, defId, year = 2024, census = 'last') {
  return page.evaluate(async ({ allocation, defId, key, year, census }) => {
    const def = window.__catalog.CATALOG.find((d) => d.id === defId)
    const lines = [...new Set(def.columns.flatMap((c) => c.terms.map((t) => t.v)))]
    const pv = await window.__pipeline.previewDef({ def, lines, key, geoKey: 't1', bbox: window.__s.bbox, year, idField: 'TAZID', allocation, census })
    const zids = pv.zones.map((z) => z.zid).join(',')
    const full = await window.__db.query(`SELECT _zid, ${def.columns.map((c) => `"${c.name}"::DOUBLE AS "${c.name}"`).join(', ')} FROM result WHERE _zid IN (${zids})`)
    const byZ = new Map(full.map((r) => [Number(r._zid), r]))
    const diffs = pv.zones.flatMap((z) => def.columns.map((c, i) => Math.abs(z.values[i] - Number(byZ.get(z.zid)?.[c.name] ?? NaN))))
    return { n: pv.zones.length, maxDiff: Math.max(...diffs), source: pv.source, sample: pv.zones[0] }
  }, { allocation, defId, key: FAKE_KEY, year, census })
}

const ALL = ['pop', 'gq', 'hh', 'du', 'hhsize', 'inc', 'veh', 'minority', 'lowinc', 'unemp', 'ejdemog', 'stu', 'privsch', 'college']
const fails = []
const check = (cond, msg) => { if (!cond) fails.push(msg); console.log(cond ? '  ok  ' : '  FAIL', msg) }

// 2. Block-weighted, MOE, shares, PEP.
const a = await runWith({ allocation: 'block', moe: true, integerize: false, pep: true }, ALL)
console.log('block run', a.res.ms, 'ms; vintages', JSON.stringify(a.res.vintages), 'notes', a.res.notes)
check(a.res.parts.every((p) => p.zonesOk === p.zones), `parts add up: ${a.res.parts.map((p) => `${p.def} ${p.zonesOk}/${p.zones}`).join(', ')}`)
check(a.cols.includes('INC_14999_M') && a.sums['min_INC_14999_M'] >= 0, 'MOE columns written and non-negative')
check(a.cols.includes('MINORITY_SH') && a.sums['max_MINORITY_SH'] <= 1 && a.sums['min_MINORITY_SH'] >= 0, 'share columns in [0, 1]')
check(!a.cols.includes('POP_RACE_SH'), 'no share column for the total itself')
check(a.cols.includes('EJ_DEMOGIDX') && a.sums['max_EJ_DEMOGIDX'] <= 1, 'derived demographic index in [0, 1]')
check(a.cols.includes('UNEMP_RT'), 'unemployment rate derived')
check(!a.cols.some((c) => c.startsWith('__total')), 'hidden totals dropped')
check(!a.res.vintages.pep && a.res.columns.find((c) => c.name === 'TOTPOP')?.dataset === 'acs5', '2024 population comes from ACS 2024, so nothing is scaled')
const pop = a.res.columns.find((c) => c.name === 'TOTPOP')
check(pop && Math.abs(pop.zones / pop.region - geo.g.blocksInZones / geo.g.blocks) < 0.2, 'TOTPOP control total plausible')
check(a.res.points.length === 3 && a.res.points.every((p) => p.n > 0), `NCES layers: ${a.res.points.map((p) => `${p.layer} ${p.n}`).join(', ')}`)
const minorityShare = a.cols.indexOf('MINORITY_SH') === a.cols.indexOf('MINORITY') + 1
check(minorityShare, 'share column placed after its count')
const incQa = a.res.columns.find((c) => c.name === 'INC_14999')
check(incQa && incQa.zones <= incQa.region + 1e-6, 'ACS zones ≤ region')

// PEP scaling still applies to census counts used for another year (keyless TIGERweb counts, 2020 → 2024: 1.1).
const a1 = await page.evaluate(async (key) => {
  const defs = window.__catalog.KEYLESS
  const go = (pep) => window.__pipeline.run({ defs, year: 2024, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 't1', options: { allocation: 'block', moe: false, integerize: false, pep, census: 'last' } }, () => {})
    .then(async () => (await window.__db.query('SELECT sum(TOTPOP)::DOUBLE AS p FROM result'))[0].p)
  return { on: await go(true), off: await go(false) }
}, FAKE_KEY)
check(Math.abs(a1.on / a1.off - 1.1) < 1e-6, `PEP factor applied to block counts (${(a1.on / a1.off).toFixed(4)})`)

// 3. Area-weighted.
const b = await runWith({ allocation: 'area', moe: true, integerize: false, pep: false }, ['inc', 'veh', 'pop'])
console.log('area run', b.res.ms, 'ms; notes', b.res.notes)
check(b.res.allocation === 'area', 'area allocation used')
const incB = b.res.columns.find((c) => c.name === 'INC_14999')
check(incB && incB.zones > 0 && incB.zones <= incB.region * 1.001, `area INC_14999 zones ${incB?.zones.toFixed(0)} of region ${incB?.region.toFixed(0)}`)
check(Math.abs(incB.zones - incQa.zones) / incQa.zones < 0.25, `area vs block within 25% (${incB.zones.toFixed(0)} vs ${incQa.zones.toFixed(0)})`)
check(b.res.parts.every((p) => p.zonesOk === p.zones), 'parts add up under area weighting')
const pvB = await previewMatches('area', 'inc')
check(pvB.n === 3 && pvB.maxDiff < 1e-6, `area preview equals the run for ${pvB.n} zones (max diff ${pvB.maxDiff}; ${pvB.source})`)

// 4. Integerize keeps totals.
const c = await runWith({ allocation: 'block', moe: false, integerize: true, pep: false }, ['inc', 'hh'])
const c0 = await runWith({ allocation: 'block', moe: false, integerize: false, pep: false }, ['inc', 'hh'])
for (const n of ['INC_14999', 'INC_49999', 'INC_50000']) {
  check(c.sums[`int_${n}`] === true && Math.abs(c.sums[n] - Math.round(c0.sums[n])) < 1e-6, `${n} integerized, total ${c.sums[n]} = round(${c0.sums[n].toFixed(2)})`)
}

const pvA = await previewMatches('block', 'inc')
check(pvA.n === 3 && pvA.maxDiff < 1e-6, `block preview equals the run for ${pvA.n} zones (max diff ${pvA.maxDiff}; ${pvA.source})`)
const h20 = await runWith({ allocation: 'block', moe: false, integerize: false, pep: false }, ['pop', 'hh'], 2020)
check(h20.res.columns.every((c) => c.dataset === 'dec') && h20.res.vintages.dec === 2020, 'a census year (2020) uses exact 2020 DHC block counts')
const pvH = await previewMatches('block', 'hh', 2020)
check(pvH.n === 3 && pvH.maxDiff < 1e-6, `Decennial preview equals the run (max diff ${pvH.maxDiff})`)
// With ACS chosen for census years, 2020 reads ACS 2020; a variable that sets the census for itself keeps it.
const h20a = await page.evaluate(async (key) => {
  const cat = window.__catalog.CATALOG
  const defs = [cat.find((d) => d.id === 'pop'), { ...cat.find((d) => d.id === 'hh'), inCensusYear: 'census' }]
  const res = await window.__pipeline.run({ defs, year: 2020, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 't1', options: { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last', censusYear: 'acs' } }, () => {})
  return Object.fromEntries(res.columns.map((c) => [c.name, c.dataset]))
}, FAKE_KEY)
check(h20a.TOTPOP === 'acs5' && h20a.HH === 'dec', `census-year setting: ACS for TOTPOP, the variable's own census choice for HH (${JSON.stringify(h20a)})`)

// 5. A 2017 target: ACS 2013–2017 is on 2010 block groups. By default the 2010 census's blocks and SF1 counts are used;
//    with the 2020 census chosen, 2020 blocks are placed in the 2010 block groups by internal point.
const g10 = await page.evaluate(async () => {
  const g = await window.__pipeline.prepareGeography('t1', window.__s.bbox, { census: 2010 })
  const ids = await window.__db.query(`SELECT geoid FROM blocks_2010`)
  return { g, blocks: ids.map((r) => String(r.geoid)) }
})
console.log('2010 geography', g10.g.blocks, 'blocks,', g10.g.blocksInZones, 'in zones')
check(g10.g.census === 2010 && g10.blocks.every((b) => b.length === 15), '2010 blocks read with 15-digit ids')
census.setBlocks(g10.blocks)
const d = await runWith({ allocation: 'block', moe: false, integerize: false, pep: true }, ['pop', 'gq', 'hh', 'du', 'hhsize', 'inc', 'veh'], 2017)
console.log('2017 run', d.res.ms, 'ms; vintages', JSON.stringify(d.res.vintages), 'notes', d.res.notes)
check(d.res.census === 2010 && d.res.vintages.acs === 2017, `2017 uses the 2010 census and ACS 2017 (${d.res.census}, ${d.res.vintages.acs})`)
check(['TOTPOP', 'GQPOP', 'HHPOP', 'HH', 'DU', 'HH_1'].every((n) => d.res.columns.find((c) => c.name === n)?.dataset === 'acs5'), '2017 population and housing come from ACS 2017 block groups')
check(d.res.parts.every((p) => p.zonesOk === p.zones), `parts add up: ${d.res.parts.map((p) => `${p.def} ${p.zonesOk}/${p.zones}`).join(', ')}`)
check(d.res.columns.filter((c) => c.dataset === 'acs5' && c.name !== 'GQPOP').every((c) => c.unallocated / c.region < 0.01), 'ACS 2017 block groups found among the 2010 blocks')
check(!d.res.vintages.pep, 'no Population Estimates scaling when ACS gives the year')
const gqStray = await page.evaluate(async () => (await window.__db.query(`SELECT count(*) AS n FROM result WHERE GQPOP > 1e-9 AND _zid NOT IN (SELECT b._zid FROM blocks_2010 b JOIN dec_wide d USING (geoid) WHERE d.P042001 > 0 AND b._zid IS NOT NULL)`))[0].n)
check(Number(gqStray) === 0, `group-quarters population lands only in zones with 2010 group quarters (${gqStray} stray zones)`)
const pv10 = await previewMatches('block', 'inc', 2017)
check(pv10.n === 3 && pv10.maxDiff < 1e-6, `2017 preview equals the run (max diff ${pv10.maxDiff}; ${pv10.source})`)

// A year with ACS by tract only (2011): every ACS table, population and housing included, is read by tract and split
// to 2010 blocks.
const f = await runWith({ allocation: 'block', moe: true, integerize: false, pep: true }, ['pop', 'gq', 'hh', 'du', 'hhsize', 'inc'], 2011)
console.log('2011 run', f.res.ms, 'ms; vintages', JSON.stringify(f.res.vintages), 'notes', f.res.notes)
check(f.res.vintages.acs === 2011 && f.res.columns.every((c) => c.dataset === 'acs5'), '2011 reads ACS 2011 for every column')
check(f.res.notes.some((n) => n.includes('read by tract')), 'note says 2011 was read by tract')
check(f.res.parts.every((p) => p.zonesOk === p.zones), `tract parts add up: ${f.res.parts.map((p) => `${p.def} ${p.zonesOk}/${p.zones}`).join(', ')}`)
check(f.res.columns.every((c) => c.zones > 0 && c.zones <= c.region * 1.0001 && c.unallocated / c.region < 0.01), 'tract estimates reach the zones and none is lost')
const pvT = await previewMatches('block', 'inc', 2011)
check(pvT.n === 3 && pvT.maxDiff < 1e-6, `tract preview equals the run (max diff ${pvT.maxDiff}; ${pvT.source})`)

// The 2010 census year itself: exact 2010 SF1 counts. A table published only by tract in a block-group year (B17001
// in 2017) is read by tract while the rest stay by block group.
const f10 = await runWith({ allocation: 'block', moe: false, integerize: false, pep: false }, ['pop', 'hhsize'], 2010)
check(f10.res.vintages.dec === 2010 && f10.res.columns.every((c) => c.dataset === 'dec') && f10.res.parts.every((p) => p.zonesOk === p.zones), '2010 reads exact 2010 SF1 counts, parts add up')
const pov = await page.evaluate(async (key) => {
  const cat = window.__catalog
  const povDef = { id: 'pov', label: 'Poverty', group: '', dataset: 'acs5', table: 'B17001', weight: 'population', complete: true,
    columns: [{ name: 'POV_BELOW', label: 'Below poverty', terms: [{ v: 'B17001_002E' }] }, { name: 'POV_ABOVE', label: 'Above poverty', terms: [{ v: 'B17001_031E' }] }] }
  const defs = [povDef, ...cat.CATALOG.filter((d) => d.id === 'inc')]
  const res = await window.__pipeline.run({ defs, year: 2017, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 't1', options: { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last' } }, () => {})
  return res
}, FAKE_KEY)
console.log('2017 mixed run notes', pov.notes)
check(pov.notes.some((n) => n.startsWith('B17001: published by tract only')), 'tract-only table detected and read by tract')
check(pov.columns.find((c) => c.name === 'POV_BELOW').zones > 0 && pov.columns.find((c) => c.name === 'INC_14999').zones > 0, 'tract and block-group tables both reach the zones')

census.setBlocks(geo.blocks)
census.setBgs([...new Set(g10.blocks.map((b) => b.slice(0, 12)))])
const e = await runWith({ allocation: 'block', moe: false, integerize: false, pep: false, census: 2020 }, ['hh', 'inc', 'veh'], 2017)
console.log('2017 run on 2020 blocks', e.res.ms, 'ms; notes', e.res.notes)
check(e.res.census === 2020 && e.res.notes.some((n) => n.includes('placed in the 2010 block group')), 'chosen 2020 census, with a note on placing blocks')
const incE = e.res.columns.find((c) => c.name === 'INC_14999')
const incD = d.res.columns.find((c) => c.name === 'INC_14999')
check(incE.unallocated / incE.region < 0.02, `2010 block groups without a 2020 block point: ${(100 * incE.unallocated / incE.region).toFixed(2)}% of the estimate`)
check(Math.abs(incE.zones / incD.zones - 1) < 0.1, `2020-block split within 10% of the 2010-block split (${incE.zones.toFixed(0)} vs ${incD.zones.toFixed(0)})`)
const pv20 = await previewMatches('block', 'inc', 2017, 2020)
check(pv20.n === 3 && pv20.maxDiff < 1e-6, `cross-census preview equals the run (max diff ${pv20.maxDiff}; ${pv20.source})`)
census.setBlocks(geo.blocks)

// Coarser levels: a census table published only by tract (PCT12), an ACS table only by county (B16001 in 2022), and
// a table the release does not have (B24010 is gone from ACS 2022). The first two are split to blocks from there; the
// third is skipped. The availability check flags all three before a run, and the preview reads them the same way.
const coarse = await page.evaluate(async (key) => {
  const col = (name, v) => ({ name, label: name, terms: [{ v }] })
  const defs = [
    { id: 'sexage', label: 'Sex by age (census)', group: '', dataset: 'dec', census: 2020, table: 'PCT12', weight: 'population', columns: [col('PCT_TOT', 'PCT12_001N'), col('PCT_M', 'PCT12_002N')] },
    { id: 'lang', label: 'Language detail', group: '', dataset: 'acs5', table: 'B16001', weight: 'population', columns: [col('LANG_TOT', 'B16001_001E'), col('LANG_EN', 'B16001_002E')] },
    { id: 'occ', label: 'Occupation detail', group: '', dataset: 'acs5', table: 'B24010', weight: 'population', columns: [col('OCC_TOT', 'B24010_001E')] },
    ...window.__catalog.CATALOG.filter((d) => ['inc', 'hh'].includes(d.id)),
  ]
  const g = await window.__pipeline.prepareGeography('t1', window.__s.bbox, { census: 2020 })
  const at = { state: g.counties[0].state, county: g.counties[0].county }
  const options = { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last' }
  const avail = {}
  for (const d of defs) avail[d.id] = await window.__pipeline.availability(d, 2022, options, key, at)
  const res = await window.__pipeline.run({ defs, year: 2022, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 't1', options }, () => {})
  const cols = (await window.__db.query(`DESCRIBE result`)).map((r) => String(r.column_name))
  const pv = []
  for (const d of defs.slice(0, 2)) {
    const lines = d.columns.map((c) => c.terms[0].v)
    const p = await window.__pipeline.previewDef({ def: d, lines, key, geoKey: 't1', bbox: window.__s.bbox, year: 2022, idField: 'TAZID', allocation: 'block' })
    const full = await window.__db.query(`SELECT _zid, ${d.columns.map((c) => `"${c.name}"::DOUBLE AS "${c.name}"`).join(', ')} FROM result WHERE _zid IN (${p.zones.map((z) => z.zid).join(',')})`)
    const byZ = new Map(full.map((r) => [Number(r._zid), r]))
    pv.push({ source: p.source, maxDiff: Math.max(...p.zones.flatMap((z) => d.columns.map((c, i) => Math.abs(z.values[i] - Number(byZ.get(z.zid)?.[c.name] ?? NaN))))) })
  }
  return { avail, notes: res.notes, columns: res.columns, cols, pv }
}, FAKE_KEY).catch((e) => ({ error: String(e) }))
if (coarse.error) check(false, `coarse levels: ${coarse.error}`)
else {
  console.log('coarse-level notes', coarse.notes)
  console.log('availability', Object.fromEntries(Object.entries(coarse.avail).map(([k, a]) => [k, a && `${a.source} ${a.level} ${a.flag}`])))
  const av = coarse.avail
  check(av.sexage?.level === 'tract' && av.sexage.flag === 'tract only', 'availability: census PCT12 flagged tract only')
  check(av.lang?.level === 'county' && av.lang.flag === 'county only', 'availability: ACS B16001 flagged county only')
  check(av.occ?.level === null && av.occ.flag === 'not in ACS 2022', 'availability: B24010 flagged as not in ACS 2022')
  check(av.inc?.flag === '' && av.inc.level === 'block group' && av.hh?.flag === '', 'availability: block-group tables not flagged')
  const qa = (n) => coarse.columns.find((c) => c.name === n)
  check(coarse.notes.some((n) => n.startsWith('PCT12: published by tract only in the 2020 census')) && qa('PCT_TOT')?.zones > 0, 'tract-only census table read by tract and split to blocks')
  check(Math.abs(qa('PCT_TOT').zones + qa('PCT_TOT').unallocated - qa('PCT_TOT').region) / qa('PCT_TOT').region < 0.2, `PCT12 reaches the zones (${qa('PCT_TOT').zones.toFixed(0)} of ${qa('PCT_TOT').region.toFixed(0)})`)
  check(coarse.notes.some((n) => n.startsWith('B16001: published by county only in ACS 2022')) && qa('LANG_TOT')?.zones > 0 && qa('LANG_TOT').zones <= qa('LANG_TOT').region + 1e-6, 'county-only ACS table read by county and split to blocks')
  check(coarse.notes.some((n) => n.startsWith('Occupation detail: skipped')) && !coarse.cols.includes('OCC_TOT'), 'table missing from the release is skipped with a note')
  check(qa('INC_14999')?.zones > 0, 'block-group tables still read alongside')
  check(coarse.pv.every((p) => p.maxDiff < 1e-6), `coarse-level previews equal the run (${coarse.pv.map((p) => `${p.source}: ${p.maxDiff}`).join('; ')})`)
}

// 6. Export: xlsx + parent rollup + extras in the dictionary.
const ex = await page.evaluate(async (key) => {
  const cat = window.__catalog
  const defs = cat.CATALOG.filter((d) => ['inc', 'minority', 'ejdemog', 'pop'].includes(d.id))
  // Parent field: any other zone field (the sample tracts have a county or tract code).
  const parent = window.__s.fields.map((f) => f.name).find((n) => n !== 'TAZID')
  const run = await window.__pipeline.run({ defs, year: 2024, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [parent], geoKey: 't1', options: { allocation: 'block', moe: true, integerize: false, pep: false, census: 'last' } }, () => {})
  const ctx = { defs, run, year: 2024, idField: 'TAZID', keepFields: [parent], zoneFile: 'taz.zip', parentField: parent }
  const out = await window.__export.exportBundle(ctx, { formats: ['xlsx', 'gpkg'], crs: 'source', baseName: 'eng', decimals: 2, docs: true })
  const buf = new Uint8Array(await out.blob.arrayBuffer())
  let bin = ''
  for (let i = 0; i < buf.length; i += 0x8000) bin += String.fromCharCode(...buf.subarray(i, i + 0x8000))
  return { files: out.files, b64: btoa(bin), fileName: out.fileName, parent }
}, FAKE_KEY).catch((e) => ({ error: String(e) }))
if (ex.error) check(false, `export: ${ex.error}`)
else {
  const out = path.resolve(process.env.OUT ?? 'e2e/out')
  fs.mkdirSync(out, { recursive: true })
  fs.writeFileSync(path.join(out, ex.fileName), Buffer.from(ex.b64, 'base64'))
  check(ex.files.some((f) => f.name === 'eng.xlsx') && ex.files.some((f) => f.name === `eng_by_${ex.parent}.csv`), `bundle files: ${ex.files.map((f) => `${f.name} ${f.bytes}`).join(', ')}`)
  console.log('bundle written to', path.join(out, ex.fileName))
}

await browser.close()
console.log(fails.length ? `\n${fails.length} FAILED` : '\nall engine checks passed')
process.exit(fails.length ? 1 : 0)
