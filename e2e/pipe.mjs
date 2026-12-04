import { chromium } from 'playwright'
import path from 'node:path'
const browser = await chromium.launch(); const page = await browser.newPage()
page.on('console', (m) => { if (['error', 'warning'].includes(m.type())) console.log('console', m.type(), m.text().slice(0, 300)) })
await page.goto('http://localhost:5199/'); await page.waitForFunction(() => window.__pipeline)
const key = process.env.CENSUS_API_KEY ?? ''
const r = await page.evaluate(async ({ key, b64 }) => {
  const bytes = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0))
  const file = new File([bytes], 'taz_slco_shp.zip')
  const s = await window.__zones.importZones([file])
  const cat = window.__catalog
  const ids = key ? cat.DEFAULT_ON : []
  const defs = [...cat.CATALOG.filter((d) => ids.includes(d.id)), ...(key ? [] : cat.KEYLESS), ...cat.CATALOG.filter((d) => d.dataset === 'nces')]
  const uniq = [...new Map(defs.map((d) => [d.id, d])).values()]
  const log = []
  const res = await window.__pipeline.run({ defs: uniq, year: 2024, key, bbox: s.bbox, idField: 'TAZID', keepFields: [] }, (a, b) => log.push(a + ' ' + (b ?? '')))
  const rows = await window.__pipeline.resultRows(3, 'TOTPOP')
  return { res, rows, log: log.slice(-6) }
}, { key, b64: (await import('node:fs')).readFileSync(path.resolve(import.meta.dirname, 'fixtures/taz_slco_shp.zip')).toString('base64') })
console.log(JSON.stringify(r, null, 1).slice(0, 4000))
await browser.close()
