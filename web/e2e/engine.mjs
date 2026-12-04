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
  const g = await window.__pipeline.prepareGeography('t1', s.bbox)
  const ids = await window.__db.query(`SELECT geoid FROM blocks`)
  const ov = await window.__pipeline.findOverlaps()
  return { g, s: { count: s.count, bbox: s.bbox }, blocks: ids.map((r) => String(r.geoid)), overlaps: ov.length }
}, b64)
census.setBlocks(geo.blocks)
const bgs = [...new Set(geo.blocks.map((b) => b.slice(0, 12)))]
console.log('geography', geo.g.counties.map((c) => c.name), geo.g.blocks, 'blocks,', geo.g.blocksInZones, 'in zones,', bgs.length, 'BGs, overlaps', geo.overlaps)

async function runWith(options, ids) {
  return page.evaluate(async ({ options, ids, key }) => {
    const cat = window.__catalog
    const defs = cat.CATALOG.filter((d) => ids.includes(d.id))
    const res = await window.__pipeline.run({ defs, year: 2024, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 't1', options }, () => {})
    const cols = (await window.__db.query(`DESCRIBE result`)).map((r) => String(r.column_name))
    const sums = (await window.__db.query(`SELECT ${cols.filter((c) => !['TAZID', 'geom', '_zid'].includes(c)).map((c) => `sum("${c}")::DOUBLE AS "${c}", min("${c}")::DOUBLE AS "min_${c}", max("${c}")::DOUBLE AS "max_${c}", bool_and("${c}" = round("${c}")) AS "int_${c}"`).join(', ')} FROM result`))[0]
    return { res, cols, sums }
  }, { options, ids, key: FAKE_KEY })
}


// The builder's preview must give the same numbers as a full run for its three zones.
async function previewMatches(allocation, defId) {
  return page.evaluate(async ({ allocation, defId, key }) => {
    const def = window.__catalog.CATALOG.find((d) => d.id === defId)
    const lines = [...new Set(def.columns.flatMap((c) => c.terms.map((t) => t.v)))]
    const pv = await window.__pipeline.previewDef({ def, lines, key, geoKey: 't1', bbox: window.__s.bbox, year: 2024, idField: 'TAZID', allocation })
    const zids = pv.zones.map((z) => z.zid).join(',')
    const full = await window.__db.query(`SELECT _zid, ${def.columns.map((c) => `"${c.name}"::DOUBLE AS "${c.name}"`).join(', ')} FROM result WHERE _zid IN (${zids})`)
    const byZ = new Map(full.map((r) => [Number(r._zid), r]))
    const diffs = pv.zones.flatMap((z) => def.columns.map((c, i) => Math.abs(z.values[i] - Number(byZ.get(z.zid)?.[c.name] ?? NaN))))
    return { n: pv.zones.length, maxDiff: Math.max(...diffs), source: pv.source, sample: pv.zones[0] }
  }, { allocation, defId, key: FAKE_KEY })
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
check(a.res.vintages.pep?.includes('2024'), `PEP vintage recorded (${a.res.vintages.pep})`)
const pop = a.res.columns.find((c) => c.name === 'TOTPOP')
check(pop && Math.abs(pop.zones / pop.region - geo.g.blocksInZones / geo.g.blocks) < 0.2, 'TOTPOP control total plausible')
check(a.res.points.length === 3 && a.res.points.every((p) => p.n > 0), `NCES layers: ${a.res.points.map((p) => `${p.layer} ${p.n}`).join(', ')}`)
const minorityShare = a.cols.indexOf('MINORITY_SH') === a.cols.indexOf('MINORITY') + 1
check(minorityShare, 'share column placed after its count')
const incQa = a.res.columns.find((c) => c.name === 'INC_14999')
check(incQa && incQa.zones <= incQa.region + 1e-6, 'ACS zones ≤ region')

// PEP scaling: TOTPOP with PEP is 1.1 × without.
const a0 = await runWith({ allocation: 'block', moe: false, integerize: false, pep: false }, ['pop'])
check(Math.abs(a.sums.TOTPOP / a0.sums.TOTPOP - 1.1) < 1e-6, `PEP factor applied (${(a.sums.TOTPOP / a0.sums.TOTPOP).toFixed(4)})`)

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
const pvH = await previewMatches('block', 'hh')
check(pvH.n === 3 && pvH.maxDiff < 1e-6, `Decennial preview equals the run (max diff ${pvH.maxDiff})`)

// 5. Export: xlsx + parent rollup + extras in the dictionary.
const ex = await page.evaluate(async (key) => {
  const cat = window.__catalog
  const defs = cat.CATALOG.filter((d) => ['inc', 'minority', 'ejdemog', 'pop'].includes(d.id))
  // Parent field: any other zone field (the sample tracts have a county or tract code).
  const parent = window.__s.fields.map((f) => f.name).find((n) => n !== 'TAZID')
  const run = await window.__pipeline.run({ defs, year: 2024, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [parent], geoKey: 't1', options: { allocation: 'block', moe: true, integerize: false, pep: false } }, () => {})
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
