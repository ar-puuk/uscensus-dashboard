// Renders each design board (.design-canvas/root/project/*.dc.html) to e2e/out/boards/<Board>.png at its preview size.
import { chromium } from 'playwright'
import fs from 'node:fs'
import path from 'node:path'
const dir = path.resolve(import.meta.dirname, '../.design-canvas/root/project')
const out = path.resolve('e2e/out/boards')
const b = await chromium.launch()
for (const f of fs.readdirSync(dir).filter((f) => f.endsWith('.dc.html') && !f.includes('light'))) {
  const html = fs.readFileSync(path.join(dir, f), 'utf8')
  const m = html.match(/"\$preview":\{"width":(\d+),"height":(\d+)\}/)
  const p = await b.newPage({ viewport: { width: +(m?.[1] ?? 1440), height: +(m?.[2] ?? 900) } })
  await p.goto(new URL('file:///' + path.join(dir, f).split(path.sep).join('/')).href)
  await p.waitForTimeout(1500)
  await p.screenshot({ path: path.join(out, f.replace('.dc.html', '.png')), fullPage: true })
  console.log(f, m?.[1], m?.[2])
  await p.close()
}
await b.close()
