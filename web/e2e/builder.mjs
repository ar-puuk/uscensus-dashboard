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

// 2. Manual groups, from three age bins.
await page.getByRole('button', { name: 'Combine' }).first().click()
await page.getByRole('button', { name: 'Breakpoints' }).first().click()
for (const v of ['18 and 19 years', '65 and 66 years']) await page.getByRole('button', { name: v, exact: true }).click()
await page.getByRole('button', { name: 'Manual' }).nth(1).click() // Age (Sex has no breakpoints, so it is first for Breakpoints but not for Manual)
const leftOut = page.getByRole('group', { name: 'Left out' })
// A real pointer drag (Playwright's one-shot dragTo starts no HTML5 drag here).
{
  const src = page.getByRole('button', { name: '5 to 9 years', exact: true })
  await leftOut.scrollIntoViewIfNeeded()
  const a = await src.boundingBox(), b = await leftOut.boundingBox()
  await page.mouse.move(a.x + a.width / 2, a.y + a.height / 2)
  await page.mouse.down()
  await page.mouse.move(a.x + a.width / 2 + 10, a.y + a.height / 2 + 10, { steps: 5 })
  await page.mouse.move(b.x + b.width / 2, b.y + b.height / 2, { steps: 10 })
  await page.mouse.up()
}
check(await leftOut.getByRole('button', { name: '5 to 9 years', exact: true }).isVisible(), 'drag moves a value into "Left out"')
check(await page.getByText(/not counted|Left out/).first().isVisible(), 'left-out values are shown')
await shot('8-builder-drag')
// Keyboard/click path: pick the chip, then "Move here" on the first group.
await leftOut.getByRole('button', { name: '5 to 9 years', exact: true }).click()
const firstGroup = page.locator('.mcol').first()
await firstGroup.getByRole('button', { name: /Move “5 to 9 years” here/ }).click()
check(await firstGroup.getByRole('button', { name: '5 to 9 years', exact: true }).isVisible(), 'click-to-move puts it back')
check((await leftOut.getByRole('button').count()) === 0, '"Left out" is empty again')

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
check(await page.locator('.orow.added').getByText('Under 5 years').isVisible(), 'added column listed with its label')
await page.locator('.prev thead th', { hasText: 'AGE_U5' }).waitFor({ timeout: 60000 })
check(true, 'preview shows the added column')
check(await page.getByText(/Added columns reuse lines/).isVisible(), 'parts-add-up note shown')
await page.locator('.prev').scrollIntoViewIfNeeded()
await shot('9-builder-added')

// 4. Save and run: the added column reaches the result.
await page.getByRole('button', { name: /^(Add|Save) \d+ columns/ }).click()
await page.getByRole('button', { name: /Compute \d+ columns/ }).click()
await page.getByText('Control totals').waitFor({ timeout: 240000 })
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
