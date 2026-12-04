// Basemap and theme switches must not make the zones flicker: on every animation frame during a switch the zone
// layers exist, draw features, and keep their choropleth values.   node e2e/basemap.mjs  (dev server on :5199)
import { chromium } from 'playwright'

const browser = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] })
const page = await browser.newPage({ viewport: { width: 1440, height: 900 } })
const errors = []
page.on('pageerror', (e) => errors.push('pageerror ' + String(e).slice(0, 300)))
page.on('console', (m) => m.type() === 'error' && !m.text().startsWith('Failed to load resource') && errors.push('console ' + m.text().slice(0, 300)))
await page.addInitScript(() => { localStorage.setItem('zds.theme', 'dark'); localStorage.removeItem('zds.censusKey') })

const fails = []
const check = (cond, msg) => { if (!cond) fails.push(msg); console.log(cond ? '  ok  ' : '  FAIL', msg) }

/** Start sampling every frame: does the map have the zone layers, draw any zones, and still hold zone values? */
const startWatch = () =>
  page.evaluate(() => {
    const m = window.__map
    const id = Number(m.queryRenderedFeatures({ layers: ['zones-fill'] })[0]?.id)
    const w = (window.__watch = { frames: 0, noLayer: 0, noDraw: 0, noValue: 0, wantValue: m.getFeatureState({ source: 'zones', id })?.v != null, on: true })
    const tick = () => {
      if (!w.on) return
      w.frames++
      if (!m.getLayer('zones-fill') || !m.getSource('zones')) w.noLayer++
      else {
        if (!m.queryRenderedFeatures({ layers: ['zones-fill'] }).length) w.noDraw++
        if (w.wantValue && m.getFeatureState({ source: 'zones', id })?.v == null) w.noValue++
      }
      requestAnimationFrame(tick)
    }
    requestAnimationFrame(tick)
  })
const stopWatch = () => page.evaluate(() => ((window.__watch.on = false), window.__watch))
// Wait until the map has loaded the new style and its tiles (or 15 s): idle may already have fired.
const settle = () => page.waitForFunction(() => window.__map.loaded() && window.__map.areTilesLoaded(), null, { timeout: 15000, polling: 200 }).catch(() => {})

async function switchTo(label) {
  await startWatch()
  await page.getByRole('button', { name: /Basemap:/ }).click()
  await page.getByRole('menuitemradio', { name: label }).click()
  await settle()
  await page.waitForTimeout(300)
  return stopWatch()
}

async function round(where) {
  for (const label of ['Streets', 'None', 'Light', 'Dark', 'Match theme']) {
    const w = await switchTo(label)
    check(!w.noLayer && !w.noDraw && !w.noValue, `${where}: → ${label}: ${w.frames} frames, missing layer ${w.noLayer}, nothing drawn ${w.noDraw}, values lost ${w.noValue}`)
  }
  await startWatch()
  await page.getByRole('button', { name: /Switch to (light|dark)/ }).click()
  await settle()
  await page.waitForTimeout(300)
  const w = await stopWatch()
  check(!w.noLayer && !w.noDraw && !w.noValue, `${where}: theme toggle: ${w.frames} frames, missing layer ${w.noLayer}, nothing drawn ${w.noDraw}, values lost ${w.noValue}`)
}

await page.goto('http://localhost:5199/')
await page.getByText('Local engine ready').waitFor({ timeout: 120000 })
await page.getByRole('button', { name: 'Try sample zones' }).click()
await page.getByText('2020 blocks matched').waitFor({ timeout: 180000 })
await settle()
await round('zones')

await page.getByRole('button', { name: /Year & sources/ }).last().click()
await page.getByRole('button', { name: /Choose variables/ }).click()
await page.getByRole('button', { name: /Compute \d+ columns/ }).click()
await page.getByRole('heading', { name: 'Control totals' }).waitFor({ timeout: 240000 })
await page.waitForFunction(() => !window.__app.running && window.__map.getLayer('zones-fill'), null, { timeout: 240000 })
await settle()
await round('review (choropleth)')

check(!errors.length, errors.length ? errors.join('\n') : 'no page errors')
await browser.close()
console.log(fails.length ? `\n${fails.length} FAILED` : '\nall basemap checks passed')
process.exit(fails.length ? 1 : 0)
