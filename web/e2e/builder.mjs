// Builder UI with a (fake) key: preview table, drag-and-drop manual groups, "Add column", then a run that
// writes the added column; plus the memory breakdown.   THEME=light node e2e/builder.mjs  (dev server on :5199)
import { chromium } from 'playwright'
import fs from 'node:fs'
import path from 'node:path'
import { fakeCensus } from './fake-census.mjs'

const shots = process.env.SHOTS ?? path.resolve(import.meta.dirname, 'out/shots')
const theme = process.env.THEME ?? 'dark'
fs.mkdirSync(shots, { recursive: true })
const browser = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] })
const page = await browser.newPage({ viewport: { width: 1440, height: 900 } })
const errors = []
page.on('pageerror', (e) => errors.push('pageerror ' + String(e).slice(0, 300)))
page.on('console', (m) => m.type() === 'error' && !m.text().startsWith('Failed to load resource') && errors.push('console ' + m.text().slice(0, 300)))
const census = await fakeCensus(page)
await page.addInitScript((t) => { localStorage.setItem('zds.theme', t); localStorage.setItem('zds.censusKey', 'a'.repeat(40)) }, theme)

const fails = []
const check = (cond, msg) => { if (!cond) fails.push(msg); console.log(cond ? '  ok  ' : '  FAIL', msg) }
const shot = async (n) => { await page.waitForTimeout(800); await page.screenshot({ path: path.join(shots, `${theme}-${n}.png`) }) }

await page.goto('http://localhost:5199/')
await page.getByText('Local engine ready').waitFor({ timeout: 120000 })
await page.getByRole('button', { name: 'Try sample zones' }).click()
await page.getByText('2020 blocks matched').waitFor({ timeout: 180000 })
census.setBlocks((await page.evaluate(() => window.__db.query('SELECT geoid FROM blocks'))).map((r) => String(r.geoid)))

await page.getByRole('button', { name: /Year & sources/ }).last().click()
await page.getByRole('button', { name: /Choose variables/ }).click()
await page.getByRole('button', { name: /Custom variable/ }).click()
await page.getByRole('button', { name: /B01001/ }).click()
await page.getByText('Output columns').waitFor({ timeout: 60000 })

// 1. Preview: three zones, one value per output column.
const rows = page.locator('.prev tbody tr')
await rows.nth(2).waitFor({ timeout: 60000 })
const head = await page.locator('.prev thead th').allTextContents()
const outCount = Number((await page.getByRole('heading', { name: /Output columns/ }).textContent()).match(/\d+/)[0])
check((await rows.count()) === 3 && head.length === outCount + 1, `preview: ${await rows.count()} zones × ${head.length - 1} columns (output has ${outCount})`)
check(await page.getByText(/ACS 20\d\d–20\d\d, split by/).isVisible(), 'preview names its source')

// 2. Lines between columns: three age bins from breakpoints, then drag and click-to-move in the line list.
await page.getByRole('button', { name: 'Combine' }).first().click()
await page.getByRole('button', { name: 'Breakpoints' }).first().click()
const brk = page.getByLabel('Breakpoints for Age')
await brk.fill('18, 65')
await brk.press('Tab')
const cards = page.locator('.ocard')
await cards.nth(2).waitFor()
check((await cards.count()) === 3, `breakpoints 18, 65 give ${await cards.count()} columns`)
const unit = (label) => page.locator('.unit').filter({ has: page.locator('.ul', { hasText: label }) }).first()
const linesOf = async (k) => (await cards.nth(k).locator('.ocf').textContent()).trim()
const before = await linesOf(1)
// A real pointer drag (Playwright's one-shot dragTo starts no HTML5 drag here): "5 to 9 years" onto the 18–64 column.
{
  const src = unit('5 to 9 years')
  await src.scrollIntoViewIfNeeded()
  const a = await src.boundingBox(), b = await cards.nth(1).boundingBox()
  await page.mouse.move(a.x + 30, a.y + a.height / 2)
  await page.mouse.down()
  await page.mouse.move(a.x + 40, a.y + a.height / 2 + 10, { steps: 5 })
  await page.mouse.move(b.x + b.width / 2, b.y + b.height / 2, { steps: 12 })
  await page.mouse.up()
}
const after = await linesOf(1)
check(before !== after && /Σ 28 lines/.test(after), `drag moves a line to another column (${before} → ${after})`)
check(await page.getByRole('button', { name: 'Manual', pressed: true }).isVisible(), 'dragging switches that dimension to Manual')
await shot('8-builder-drag')
// Keyboard/click path: pick the line, leave it out, then move it back to the first column.
await unit('5 to 9 years').getByRole('button', { name: /^Move/ }).click()
await page.getByRole('button', { name: 'Leave it out' }).click()
check(await page.locator('.outh', { hasText: 'Not counted' }).isVisible(), 'a line can be left out')
await unit('5 to 9 years').getByRole('button', { name: /^Move/ }).click()
await cards.first().getByRole('button', { name: /Move “5 to 9 years” here/ }).click()
check(!(await page.locator('.outh').count()) && /Σ 8 lines/.test(await linesOf(0)), `click-to-move puts it back in the first column (${await linesOf(0)})`)
check(await page.locator('.status.ok').isVisible(), 'every line used once again')

// 3. Add column: under-5s of both sexes.
await page.locator('.oh').getByRole('button', { name: 'Add column' }).click()
const adder = page.locator('.adder')
await adder.getByLabel('Column name').fill('AGE_U5')
await adder.getByLabel('Label').fill('Under 5 years')
await adder.getByLabel('Filter table lines').fill('under 5')
const boxes = adder.locator('.line input')
check((await boxes.count()) === 2, `line filter finds ${await boxes.count()} lines for "under 5"`)
for (let i = 0; i < (await boxes.count()); i++) await boxes.nth(i).check()
await adder.getByRole('button', { name: 'Add column' }).click()
check(await page.locator('.ocard.added').getByText('Under 5 years').isVisible(), 'added column listed with its label')
await page.locator('.prev thead th', { hasText: 'AGE_U5' }).waitFor({ timeout: 60000 })
check(true, 'preview shows the added column')
check(await page.getByText(/Added columns reuse lines/).isVisible(), 'parts-add-up note shown')
await page.locator('.prev').scrollIntoViewIfNeeded()
await shot('9-builder-added')

// 4. Save and run: the added column reaches the result.
await page.getByRole('button', { name: /^(Add|Save) \d+ columns/ }).click()
await page.getByRole('button', { name: /Compute \d+ columns/ }).click()
await page.getByRole('heading', { name: 'Control totals' }).waitFor({ timeout: 240000 })
await shot('9b-review')
const r = await page.evaluate(() => window.__db.query(`SELECT sum("AGE_U5")::DOUBLE AS u5, count(*) AS n FROM result`))
check(r[0].u5 > 0, `run wrote AGE_U5 (sum ${r[0].u5} over ${r[0].n} zones)`)

// 5. Memory breakdown.
await page.locator('.mem .mh').click()
check(await page.locator('.mem dt', { hasText: 'Engine' }).isVisible(), 'memory breakdown opens')
check(await page.locator('.mem dt', { hasText: 'Page heap' }).isVisible(), 'page heap reported (Chromium)')
await shot('10-memory')

check(!errors.length, errors.length ? errors.join('\n') : 'no page errors')
await browser.close()
console.log(fails.length ? `\n${fails.length} FAILED` : '\nall builder checks passed')
process.exit(fails.length ? 1 : 0)
