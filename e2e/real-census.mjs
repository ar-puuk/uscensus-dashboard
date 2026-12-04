// Runs against the real Census API with the key in CENSUS_API_KEY (never printed):
//   node --env-file=.env e2e/real-census.mjs   (dev server on :5199)
// Checks every census year path with the Salt Lake County TAZ fixture: 2024 (2020 blocks), 2020 (exact DHC),
// 2017 (2010 blocks, ACS on 2010 block groups), 2017 on 2020 blocks, 2011 (ACS by tract only) and 2010 (exact SF1).
import { chromium } from 'playwright'
import fs from 'node:fs'
import path from 'node:path'

const key = process.env.CENSUS_API_KEY ?? ''
if (!/^[0-9a-f]{40}$/i.test(key)) {
  console.log('Set CENSUS_API_KEY (for example in .env) to run this test.')
  process.exit(1)
}
const browser = await chromium.launch()
const page = await browser.newPage()
page.on('pageerror', (e) => console.log('pageerror', String(e).slice(0, 300)))
await page.goto('http://localhost:5199/')
await page.waitForFunction(() => window.__pipeline && window.__app?.engine === 'ready', null, { timeout: 120000 })
const b64 = fs.readFileSync(path.resolve(import.meta.dirname, 'fixtures/taz_slco_shp.zip')).toString('base64')
await page.evaluate(async (b64) => {
  const bytes = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0))
  window.__s = await window.__zones.importZones([new File([bytes], 'taz_slco_shp.zip')])
}, b64)

const IDS = ['pop', 'gq', 'hh', 'du', 'hhsize', 'inc', 'veh']
async function runYear(year, census = 'last', pep = false) {
  return page.evaluate(async ({ year, census, pep, key, IDS }) => {
    const defs = window.__catalog.CATALOG.filter((d) => IDS.includes(d.id))
    const res = await window.__pipeline.run({ defs, year, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 'real', options: { allocation: 'block', moe: false, integerize: false, pep, census } }, () => {})
    return res
  }, { year, census, pep, key, IDS }).catch((e) => ({ error: String(e?.message ?? e).replace(/key=[0-9a-f]+/gi, 'key=…') }))
}

const fails = []
const check = (cond, msg) => { if (!cond) fails.push(msg); console.log(cond ? '  ok  ' : '  FAIL', msg) }
const col = (r, n) => r.columns.find((c) => c.name === n)
const pct = (a, b) => `${((100 * a) / b).toFixed(1)}%`
const out = {}
for (const [label, year, census, pep] of [['2024', 2024, 'last'], ['2020', 2020, 'last'], ['2017', 2017, 'last'], ['2017 on 2020 blocks', 2017, 2020], ['2011', 2011, 'last', true], ['2010', 2010, 'last']]) {
  const r = await runYear(year, census, pep)
  if (r.error) { check(false, `${label}: ${r.error}`); continue }
  out[label] = r
  const pop = col(r, 'TOTPOP'), hh = col(r, 'HH'), gq = col(r, 'GQPOP')
  console.log(`${label}: census ${r.census}, ACS ${r.vintages.acs ?? '–'}, PEP ${r.vintages.pep ?? '–'}; TOTPOP ${Math.round(pop.zones)} (${pop.dataset}) of ${Math.round(pop.region)}, HH ${Math.round(hh.zones)}, GQ ${Math.round(gq.zones)}`)
  for (const n of r.notes) console.log('     note:', n)
  check(r.parts.every((p) => p.zonesOk === p.zones), `${label}: parts add up (${r.parts.map((p) => `${p.def} ${p.zonesOk}/${p.zones}`).join(', ')})`)
  check(pop.zones > 0.9 * pop.region && pop.zones <= pop.region * 1.0001, `${label}: ${pct(pop.zones, pop.region)} of the county's population lands in zones`)
  for (const c of r.columns.filter((c) => c.dataset === 'acs5' && c.region > 0)) {
    if (c.unallocated / c.region > 0.005) check(false, `${label}: ${c.name} unallocated ${pct(c.unallocated, c.region)}`)
  }
}
if (out['2017'] && out['2017 on 2020 blocks']) {
  const a = col(out['2017'], 'HH').zones, b = col(out['2017 on 2020 blocks'], 'HH').zones
  check(Math.abs(a / b - 1) < 0.01, `2017 households: same ACS total split by 2010 or 2020 blocks (${Math.round(a)} vs ${Math.round(b)})`)
}
if (out['2017'] && out['2020'] && out['2011']) {
  const p11 = col(out['2011'], 'TOTPOP').region, p17 = col(out['2017'], 'TOTPOP').region, p20 = col(out['2020'], 'TOTPOP').region
  check(p11 < p17 && p17 < p20, `county population grows: 2011 ${Math.round(p11)}, 2017 ${Math.round(p17)}, 2020 ${Math.round(p20)}`)
}

// Where tables are published in 2022: by block group (B19001), tract only (B17001; census PCT12), state only (B16001),
// or not at all (B24010). Coarse ones are split to blocks from there; the rest are skipped.
const lv = await page.evaluate(async (key) => {
  const col = (name, v) => ({ name, label: name, terms: [{ v }] })
  const mk = (id, dataset, table, v, extra = {}) => ({ id, label: id, group: '', dataset, table, weight: 'population', columns: [col(id.toUpperCase(), v)], ...extra })
  const defs = [mk('inc1', 'acs5', 'B19001', 'B19001_002E'), mk('pov', 'acs5', 'B17001', 'B17001_002E'), mk('sexage', 'dec', 'PCT12', 'PCT12_001N', { census: 2020 }), mk('lang', 'acs5', 'B16001', 'B16001_001E'), mk('occ', 'acs5', 'B24010', 'B24010_001E')]
  const options = { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last' }
  const g = await window.__pipeline.prepareGeography('real', window.__s.bbox, { census: 2020 })
  const avail = {}
  for (const d of defs) avail[d.id] = await window.__pipeline.availability(d, 2022, options, key, { state: g.counties[0].state, county: g.counties[0].county })
  const res = await window.__pipeline.run({ defs, year: 2022, key, bbox: window.__s.bbox, idField: 'TAZID', keepFields: [], geoKey: 'real', options }, () => {})
  return { avail, notes: res.notes, columns: res.columns }
}, key).catch((e) => ({ error: String(e?.message ?? e).replace(/key=[0-9a-f]+/gi, 'key=…') }))
if (lv.error) check(false, `levels: ${lv.error}`)
else {
  for (const [id, a] of Object.entries(lv.avail)) console.log(`  ${id}: ${a?.source} ${a?.level} ${a?.flag || '(usual)'}`)
  for (const n of lv.notes) console.log('     note:', n)
  check(lv.avail.inc1?.level === 'block group' && !lv.avail.inc1.flag, 'B19001 by block group, not flagged')
  check(lv.avail.pov?.flag === 'tract only' && lv.avail.sexage?.flag === 'tract only', 'B17001 and census PCT12 flagged tract only')
  check(lv.avail.lang?.level === null && lv.avail.occ?.level === null, `B16001 (${lv.avail.lang?.flag}) and B24010 (${lv.avail.occ?.flag}) flagged as skipped`)
  for (const n of ['POV', 'SEXAGE']) {
    const c = lv.columns.find((x) => x.name === n)
    check(c && c.zones > 0.9 * c.region, `${n}: ${c ? pct(c.zones, c.region) : '–'} of the county total lands in zones`)
  }
  check(!lv.columns.some((x) => ['LANG', 'OCC'].includes(x.name)), 'skipped tables write no columns')
}
await browser.close()
console.log(fails.length ? `\n${fails.length} FAILED` : '\nall real-census checks passed')
process.exit(fails.length ? 1 : 0)
