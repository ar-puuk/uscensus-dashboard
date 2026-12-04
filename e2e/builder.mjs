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

// 4b. Versions: one variable read from ACS B25001 in most years, ACS for 2010–2012 kept separately, and the 2010
// census's H1 in 2010. Each writes the same column; the year strip shows which one each year reads.
await page.getByRole('button', { name: /Variables/ }).first().click()
await page.getByRole('button', { name: /Custom variable/ }).click()
const tableSearch = page.locator('.tsearch input')
async function pickTotal(id) {
  await tableSearch.fill(id)
  await tableSearch.press('Enter')
  await page.getByText('Output columns').waitFor({ timeout: 60000 })
  await page.getByRole('checkbox', { name: /^The table total/ }).check()
}
await pickTotal('B25001')
await page.getByLabel('Column prefix').fill('UNITS')
await page.getByRole('button', { name: 'Add version' }).click()
await page.locator('.vmenu').getByRole('button', { name: '2010 census' }).click()
await pickTotal('H1')
check((await page.locator('.ocard input').first().inputValue()) === 'UNITS_TOT', 'a later version takes the first version’s column name')
await page.getByRole('button', { name: 'Add version' }).click()
await page.locator('.vmenu').getByRole('button', { name: /ACS for some years/ }).click()
await page.getByLabel('First release').selectOption('2010')
await page.getByLabel('Last release').selectOption('2012')
await pickTotal('B25001')
const strip = Object.fromEntries((await page.locator('.yc').evaluateAll((els) => els.map((e) => e.getAttribute('title')))).map((t) => [t.slice(0, 4), t]))
console.log('  year strip', strip['2010'], '|', strip['2011'], '|', strip['2017'], '|', strip['2020'])
check(/2010 census · H1/.test(strip['2010']) && /ACS 2010–2012 · B25001/.test(strip['2011']) && /ACS, all years · B25001/.test(strip['2017']) && /ACS, all years/.test(strip['2020']), 'year strip: 2010 census, ACS 2010–2012, then ACS all years')
check((await page.locator('.vchip').count()) === 3, 'three version chips')
// Census years read the census by default; the variable can ask for ACS there instead.
const title2010 = () => page.locator('.yc').first().getAttribute('title')
await page.getByRole('radio', { name: /the ACS estimate/ }).check()
const acs2010 = await title2010()
await page.getByRole('radio', { name: /the census count/ }).check()
check(/^2010: ACS 2010–2012/.test(acs2010) && /^2010: 2010 census/.test(await title2010()), `census-year choice switches 2010 to ACS and back (${acs2010})`)
await shot('9c-builder-versions')
await page.getByRole('button', { name: /^(Add|Save) 1 column · 3 versions/ }).click()
const saved = await page.evaluate(() => window.__app.mine.find((d) => d.columns[0]?.name === 'UNITS_TOT'))
check(saved && saved.dataset === 'acs5' && saved.versions?.length === 2, `saved with ${saved?.versions?.length} more versions`)
const byYear = await page.evaluate(async (key) => {
  const d = window.__app.mine.find((x) => x.columns[0]?.name === 'UNITS_TOT')
  const out = {}
  const acsFirst = await window.__pipeline.run({ defs: [{ ...d, acsInCensusYear: true }], year: 2010, key, bbox: window.__app.zones.bbox, idField: window.__app.idField, keepFields: [], geoKey: window.__app.geoKey, options: { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last' } }, () => {})
  out.acsIn2010 = acsFirst.columns[0]?.dataset
  for (const year of [2010, 2011, 2024]) {
    const r = await window.__pipeline.run({ defs: [d], year, key, bbox: window.__s?.bbox ?? window.__app.zones.bbox, idField: window.__app.idField, keepFields: [], geoKey: window.__app.geoKey, options: { allocation: 'block', moe: false, integerize: false, pep: false, census: 'last' } }, () => {})
    out[year] = { dataset: r.columns[0]?.dataset, zones: r.columns[0]?.zones, notes: r.notes }
  }
  return out
}, 'a'.repeat(40)).catch((e) => ({ error: String(e) }))
if (byYear.error) check(false, `version runs: ${byYear.error}`)
else console.log('  notes', JSON.stringify(Object.fromEntries(Object.entries(byYear).map(([y, r]) => [y, r.notes]))))
if (!byYear.error) check(byYear.acsIn2010 === 'acs5', `with ACS chosen for census years, 2010 reads ${byYear.acsIn2010}`)
if (!byYear.error) check(byYear[2010].dataset === 'dec' && byYear[2011].dataset === 'acs5' && byYear[2024].dataset === 'acs5' && [2010, 2011, 2024].every((y) => byYear[y].zones > 0), `runs read the census in 2010 and ACS in 2011 and 2024 (${[2010, 2011, 2024].map((y) => `${y} ${byYear[y].dataset}`).join(', ')})`)

// 5. Memory breakdown.
await page.locator('.mem .mh').click()
check(await page.locator('.mem dt', { hasText: 'Engine' }).isVisible(), 'memory breakdown opens')
check(await page.locator('.mem dt', { hasText: 'Page heap' }).isVisible(), 'page heap reported (Chromium)')
await shot('10-memory')

check(!errors.length, errors.length ? errors.join('\n') : 'no page errors')
await browser.close()
console.log(fails.length ? `\n${fails.length} FAILED` : '\nall builder checks passed')
process.exit(fails.length ? 1 : 0)
