// Runs the keyless pipeline on a fixture, exports every format in both CRSs, and saves the files to OUT for checking.
import { chromium } from 'playwright'
import path from 'node:path'
import fs from 'node:fs'
const fixture = process.argv[2] ?? 'taz_slco_shp.zip'
const outDir = process.env.OUT ?? path.resolve(import.meta.dirname, 'out')
fs.mkdirSync(outDir, { recursive: true })
const browser = await chromium.launch(); const page = await browser.newPage()
page.on('console', (m) => { if (m.type() === 'error') console.log('console', m.text().slice(0, 300)) })
page.on('pageerror', (e) => console.log('pageerror', String(e).slice(0, 300)))
await page.goto('http://localhost:5199/'); await page.waitForFunction(() => window.__export)
const b64 = fs.readFileSync(path.resolve(import.meta.dirname, 'fixtures', fixture)).toString('base64')
const r = await page.evaluate(async ({ b64, fixture }) => {
  const bytes = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0))
  const s = await window.__zones.importZones([new File([bytes], fixture)])
  const cat = window.__catalog
  const defs = [...cat.KEYLESS, ...cat.CATALOG.filter((d) => d.dataset === 'nces')]
  const input = { defs, year: 2024, key: '', bbox: s.bbox, idField: 'TAZID', keepFields: s.fields.map((f) => f.name).filter((n) => n !== 'TAZID'), geoKey: 'x1' }
  const run = await window.__pipeline.run(input)
  const ctx = { defs, run, year: 2024, idField: 'TAZID', keepFields: input.keepFields, zoneFile: s.fileName }
  const out = []
  for (const f of window.__export.FORMATS) {
    for (const crs of f.crs === 'any' ? ['source', 'wgs84'] : ['wgs84']) {
      for (const docs of f.id === 'gpkg' && crs === 'source' ? [false, true] : [false]) {
        try {
          const o = await window.__export.exportResult(ctx, { format: f.id, crs, baseName: `t_${crs}`, decimals: 2, docs })
          const buf = new Uint8Array(await o.blob.arrayBuffer())
          let bin = ''; for (let i = 0; i < buf.length; i += 0x8000) bin += String.fromCharCode(...buf.subarray(i, i + 0x8000))
          out.push({ id: f.id, crs, docs, fileName: o.fileName, size: buf.length, crsLabel: o.crsLabel, notes: o.notes, ms: o.ms, fields: o.fields.slice(0, 4), b64: btoa(bin) })
        } catch (e) { out.push({ id: f.id, crs, error: String(e?.stack ?? e).slice(0, 500) }) }
      }
    }
  }
  return { crs: s.crs, out }
}, { b64, fixture })
console.log('source crs', JSON.stringify(r.crs).slice(0, 200))
for (const o of r.out) {
  if (o.error) { console.log('FAIL', o.id, o.crs, o.error); continue }
  fs.writeFileSync(path.join(outDir, (o.docs ? 'docs_' : '') + o.fileName), Buffer.from(o.b64, 'base64'))
  console.log(o.id.padEnd(8), o.crs.padEnd(7), String(o.size).padStart(8), o.ms + 'ms', o.fileName, '|', o.crsLabel, o.notes.join(' '))
}
console.log(JSON.stringify(r.out.find((o) => o.id === 'shp')?.fields))
await browser.close()
