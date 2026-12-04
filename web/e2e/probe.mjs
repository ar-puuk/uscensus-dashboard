import { chromium } from 'playwright'
import path from 'node:path'
import fs from 'node:fs'
const browser = await chromium.launch(); const page = await browser.newPage()
await page.goto('http://localhost:5199/'); await page.waitForFunction(() => window.__zones)
const b64 = fs.readFileSync(path.resolve(import.meta.dirname, 'fixtures/taz_slco_shp.zip')).toString('base64')
const r = await page.evaluate(async ({ b64, sql }) => {
  const db = window.__db, out = [], saved = {}
  const bytes = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0))
  await window.__zones.importZones([new File([bytes], 'z.zip')])
  for (const s of sql) {
    try {
      if (s.startsWith('FILES ')) { const [, ...fs] = s.split(' '); await db.prepareOutput(fs); out.push('prepared'); continue }
      if (s.startsWith('SAVE ')) { const b = await db.getFile(s.slice(5)); let bin = ''; for (const x of b) bin += String.fromCharCode(x); saved[s.slice(5)] = btoa(bin); out.push('saved ' + s.slice(5)); continue }
      if (s.startsWith('GET ')) { const b = await db.getFile(s.slice(4)); out.push(s + ' ' + b.length + ' bytes0-7=' + Array.from(b.slice(0, 8)).join(',') + ' tail=' + Array.from(b.slice(-4)).join(',')); continue }
      out.push(s.slice(0, 80) + ' => ' + JSON.stringify(await db.query(s)).slice(0, 600))
    } catch (e) { out.push(s.slice(0, 80) + ' FAIL ' + String(e).slice(0, 300)) }
  }
  return { text: out.join('\n'), saved }
}, { b64, sql: JSON.parse(fs.readFileSync(0, 'utf8')) })
console.log(r.text); const dir = process.env.OUT; if (dir) { fs.mkdirSync(dir, { recursive: true }); for (const [k, v] of Object.entries(r.saved)) fs.writeFileSync(path.join(dir, k), Buffer.from(v, 'base64')) }
await browser.close()
