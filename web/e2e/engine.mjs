// Engine test without a Census key: TIGERweb and NCES are live; api.census.gov data calls are answered with
// synthetic, internally consistent numbers so the ACS, Decennial and Population Estimates paths run for real.
//   node e2e/engine.mjs   (dev server on :5199)
import { chromium } from 'playwright'
import fs from 'node:fs'
import path from 'node:path'

const FAKE_KEY = 'a'.repeat(40)
const browser = await chromium.launch()
const page = await browser.newPage()
page.on('console', (m) => m.type() === 'error' && console.log('console', m.text().slice(0, 300)))

// Every block group / block gets values derived from its id so they differ; MOE = 30% of the estimate.
const hash = (s) => [...s].reduce((a, c) => (a * 31 + c.charCodeAt(0)) % 9973, 7)
let bgs = []
let blocks = []
await page.route(/api\.census\.gov\/data\/.*(acs5|dec\/dhc|pep\/charv)\?/, async (route) => {
  const u = new URL(route.request().url())
  const vars = u.searchParams.get('get').split(',')
  const forGeo = u.searchParams.get('for') ?? ''
  const ins = u.searchParams.getAll('in')
  const state = ins.find((x) => x.startsWith('state:'))?.slice(6)
  const county = ins.find((x) => x.startsWith('county:'))?.slice(7)
  let body
  if (u.pathname.includes('pep/charv')) {
    const counties = [...new Set(blocks.map((b) => b.slice(2, 5)))]
    body = [[...vars, 'state', 'county'], ...counties.flatMap((c) => [
      vars.map((v) => (v === 'POP' ? '1000' : v === 'YEAR' ? '2020' : '4')).concat([state, c]),
      vars.map((v) => (v === 'POP' ? '1100' : v === 'YEAR' ? '2024' : '7')).concat([state, c]),
      vars.map((v) => (v === 'POP' ? '600' : v === 'YEAR' ? '2024' : '7')).concat([state, c]), // a breakdown row, ignored
    ])]
  } else if (forGeo.startsWith('block group')) {
    const mine = bgs.filter((g) => g.startsWith(state + county))
    // Lines are made so that _001 is the sum of _002.._0nn for each table; MOE lines are 30% of the estimate.
    body = [[...vars, 'state', 'county', 'tract', 'block group'], ...mine.map((g) => {
      const h = hash(g)
      return vars.map((v) => {
        const line = Number(v.match(/_(\d{3})[EM]$/)?.[1] ?? 1)
        const est = line === 1 ? 0 : ((h + line * 13) % 40) + 1
        const tableSum = (n) => Array.from({ length: n - 1 }, (_, i) => ((h + (i + 2) * 13) % 40) + 1).reduce((a, b) => a + b, 0)
        const width = { B19001: 17, B08201: 6, B08202: 5, B03002: 21, C17002: 8, C16002: 14, B15002: 35, B23025: 7, B01001: 49 }[v.split('_')[0]] ?? 10
        const e = line === 1 ? tableSum(width) : est
        return String(v.endsWith('M') ? Math.round(e * 0.3) : e)
      }).concat([g.slice(0, 2), g.slice(2, 5), g.slice(5, 11), g.slice(11)])
    })]
  } else {
    const mine = blocks.filter((b) => b.startsWith(state + county))
    body = [[...vars, 'state', 'county', 'tract', 'block'], ...mine.map((b) => {
      const h = hash(b) % 5
      // H9: 002..008 sizes, 001 = sum; P1/P18/H1 simple.
      return vars.map((v) => {
        if (v === 'H9_001N') return String(7 * h)
        if (/^H9_00[2-8]N$/.test(v)) return String(h)
        if (v === 'P1_001N') return String(3 * h)
        if (v === 'P18_001N') return String(h % 2)
        if (v === 'H1_001N') return String(8 * h)
        return String(h)
      }).concat([b.slice(0, 2), b.slice(2, 5), b.slice(5, 11), b.slice(11)])
    })]
  }
  await route.fulfill({ status: 200, contentType: 'application/json', headers: { 'access-control-allow-origin': '*' }, body: JSON.stringify(body) })
})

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
blocks = geo.blocks
bgs = [...new Set(blocks.map((b) => b.slice(0, 12)))]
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

// 4. Integerize keeps totals.
const c = await runWith({ allocation: 'block', moe: false, integerize: true, pep: false }, ['inc', 'hh'])
const c0 = await runWith({ allocation: 'block', moe: false, integerize: false, pep: false }, ['inc', 'hh'])
for (const n of ['INC_14999', 'INC_49999', 'INC_50000']) {
  check(c.sums[`int_${n}`] === true && Math.abs(c.sums[n] - Math.round(c0.sums[n])) < 1e-6, `${n} integerized, total ${c.sums[n]} = round(${c0.sums[n].toFixed(2)})`)
}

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
