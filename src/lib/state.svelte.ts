import { untrack } from 'svelte'
import { CATALOG, DEFAULT_ON, KEYLESS, PRESETS, columnCount } from './catalog'
import { loadKey, saveKey, verifyKey } from './census'
import { query, warmUp } from './db'
import { loadMine, migrateDef, saveMine } from './builder'
import { availability, blocksTable, defForYear, findOverlaps, prepareBlockGroups, prepareGeography, run as runPipeline, runPlan, zoneStatsTable, type Availability, type Geography, type Overlap, type RunResult } from './pipeline'
import { acsBgYears, cachedReleases, lastCensus, loadReleases, pepYearFor, targetYears, type Releases } from './releases'
import { shortNames } from './writers'
import { importZones, zonesGeoJson, type ZoneSummary } from './zones'
import { recipeJson, type ExportContext } from './export'
import type { CheckReport } from './checks'
import { loadSelections, saveSelections, type Saved } from './select'
import { KeyError } from './fetcher'
import type { RunOptions, VariableDef, Weight } from './types'

export type Step = 'start' | 'zones' | 'sources' | 'variables' | 'builder' | 'review' | 'export'
export const STEPS: { id: Step; title: string; sub: string }[] = [
  { id: 'zones', title: 'Zones', sub: 'Upload TAZ / MAZ layer' },
  { id: 'sources', title: 'Year & sources', sub: 'Vintage and allocation' },
  { id: 'variables', title: 'Variables', sub: 'Pick from the catalog' },
  { id: 'review', title: 'Review', sub: 'Map, QA and control totals' },
  { id: 'export', title: 'Export', sub: 'Any GIS format' },
]

export type KeyState = 'none' | 'unverified' | 'checking' | 'ok' | 'bad'

/** Data sets that only the Census API (with a key) can provide. */
export const needsKey = (d: VariableDef) => d.dataset === 'acs5' || d.dataset === 'dec'

/** Keyless stand-ins used when there is no key (TIGERweb block counts). */
const SUBSTITUTES: Record<string, string> = { pop: 'pop_tiger', du: 'du_tiger' }

export interface Toast {
  id: number
  kind: 'ok' | 'warn' | 'bad' | 'info'
  text: string
}

export type SourceId = 'acs5' | 'dec' | 'nces-public' | 'nces-private' | 'nces-college'

/** Which source switch a definition belongs to. */
export function sourceOf(d: VariableDef): SourceId {
  if (d.dataset === 'nces') return d.table.includes('PRIVATE') ? 'nces-private' : d.table.includes('POSTSECONDARY') ? 'nces-college' : 'nces-public'
  return d.dataset === 'tiger' ? 'dec' : d.dataset
}

export interface ZoneStat {
  blocks: number
  bgs: number
  county: string
  pop: number
  hu: number
}

export interface Naming {
  prefix: string
  suffix: string
  /** Upper case, 10 characters or fewer: names survive a Shapefile unchanged. */
  shpSafe: boolean
}

const OPTIONS_STORE = 'zds.options'
const loadPrefs = (): { options?: Partial<RunOptions>; naming?: Partial<Naming> } => {
  try {
    return JSON.parse(localStorage.getItem(OPTIONS_STORE) ?? '{}')
  } catch {
    return {}
  }
}

export interface ZoneArea {
  zid: number
  km2: number
}

/** Spherical polygon area in km² (rings in lon/lat), enough for density shading. */
function sphericalKm2(g: GeoJSON.Geometry | null): number {
  if (!g) return 0
  const R = 6378.137
  const ring = (r: number[][]) => {
    let a = 0
    for (let i = 0; i < r.length - 1; i++) {
      const [x1, y1] = r[i]
      const [x2, y2] = r[i + 1]
      a += ((x2 - x1) * Math.PI) / 180 * (2 + Math.sin((y1 * Math.PI) / 180) + Math.sin((y2 * Math.PI) / 180))
    }
    return Math.abs((a * R * R) / 2)
  }
  const poly = (p: number[][][]) => p.reduce((s, r, i) => s + (i ? -1 : 1) * ring(r), 0)
  if (g.type === 'Polygon') return poly(g.coordinates)
  if (g.type === 'MultiPolygon') return g.coordinates.reduce((s, p) => s + poly(p), 0)
  return 0
}

class AppState {
  basemap = $state<'auto' | 'dark' | 'light' | 'streets' | 'none'>((localStorage.getItem('zds.basemap') as 'auto') ?? 'auto')
  theme = $state<'dark' | 'light'>((localStorage.getItem('zds.theme') as 'dark' | 'light') ?? (matchMedia('(prefers-color-scheme: light)').matches ? 'light' : 'dark'))
  step = $state<Step>('start')
  /** Project name shown in the top bar and saved in recipes; defaults to the zone file's name. */
  project = $state('')
  engine = $state<'loading' | 'ready' | 'error'>('loading')
  engineError = $state('')

  // Zones
  zones = $state.raw<ZoneSummary | null>(null)
  zonesGj = $state.raw<GeoJSON.FeatureCollection | null>(null)
  zoneArea = $state.raw<Map<number, number>>(new Map())
  zonesBusy = $state(false)
  zonesError = $state('')
  idField = $state('')
  keepFields = $state<string[]>([])
  zonesToken = $state(0)
  /** Optional parent zone field (MAZ → TAZ): kept in the output, and a roll-up table is added to the bundle. */
  parentField = $state('')

  // Geography read in the background after upload
  geo = $state.raw<Geography | null>(null)
  geoBusy = $state(false)
  geoError = $state('')
  geoStage = $state('')
  zoneStats = $state.raw<Map<number, ZoneStat>>(new Map())
  overlaps = $state.raw<Overlap[]>([])
  repairedIds = $state.raw<number[]>([])
  /** Zones to outline on the map (from a "View" or "Show on map" action). */
  highlight = $state.raw<{ ids: number[]; label: string } | null>(null)
  /** Automatic checks on the result (kept for the export), and the selections the user wrote on the Review step. */
  checkReport = $state.raw<CheckReport | null>(null)
  selections = $state<Saved[]>(loadSelections())
  /** How many zones each saved selection selected in the current result (for methods.md). */
  selCounts = $state<Record<string, number>>({})

  // Year and key
  /** What the Census API has published (from its metadata), refreshed in the background on start. */
  releases = $state.raw<Releases>(cachedReleases())
  year = $state(Math.max(...acsBgYears(cachedReleases())))
  key = $state(loadKey())
  keyState = $state<KeyState>(loadKey() ? 'unverified' : 'none')
  rememberKey = $state(!!loadKey())

  // Variables
  mine = $state<VariableDef[]>(loadMine())
  selected = $state<string[]>([...DEFAULT_ON])
  weights = $state<Record<string, Weight>>({})
  editing = $state.raw<VariableDef | null>(null)
  /** Where each chosen Census variable comes from in the target year, and at what level, by definition id. */
  avail = $state.raw<Record<string, Availability | null>>({})
  #availDone = new Map<string, Availability | null>()
  #availRun = 0
  /** Sources switched off on the Year & sources step; their variables are skipped. */
  sourcesOff = $state<SourceId[]>([])
  options = $state<RunOptions>({ allocation: 'block', moe: false, integerize: false, pep: false, census: 'last', censusYear: 'census', ...loadPrefs().options })
  naming = $state<Naming>({ prefix: '', suffix: '', shpSafe: false, ...loadPrefs().naming })
  pendingRecipe: { idField?: string; keepFields?: string[] } | null = null

  // Run
  running = $state(false)
  progress = $state<string[]>([])
  runError = $state('')
  result = $state.raw<RunResult | null>(null)
  /** Blocks in the counties read that fall in no zone (after a run). */
  outside = $state.raw<{ blocks: number; pop: number; hu: number } | null>(null)
  resultSig = $state('')
  /** Columns in the result table, in order (id and kept fields first). */
  resultCols = $state<string[]>([])

  toasts = $state<Toast[]>([])
  #toastId = 0

  constructor() {
    $effect.root(() => {
      $effect(() => {
        document.documentElement.dataset.theme = this.theme
        localStorage.setItem('zds.theme', this.theme)
      })
      $effect(() => {
        localStorage.setItem('zds.basemap', this.basemap)
      })
      $effect(() => {
        localStorage.setItem(OPTIONS_STORE, JSON.stringify({ options: this.options, naming: this.naming }))
      })
      // Check where the chosen Census variables are published in this year (cached, so a change re-checks only what is new).
      $effect(() => {
        const defs = this.chosenRaw.filter(needsKey)
        const year = this.year
        const options = { census: this.options.census, pep: false, censusYear: this.options.censusYear }
        const key = this.hasKey ? this.key.trim() : ''
        const geo = this.geo
        void this.releases
        untrack(() => this.checkAvailability(defs, year, options, key, geo))
      })
      // The blocks follow the census the year uses: read them (in the background) whenever that changes.
      $effect(() => {
        void this.census
        if (this.zones && this.zonesToken) untrack(() => this.readGeography())
      })
    })
    warmUp()
      .then(() => (this.engine = 'ready'))
      .catch((e) => {
        this.engine = 'error'
        this.engineError = String(e?.message ?? e)
      })
    loadReleases().then((r) => {
      const latest = Math.max(...acsBgYears(this.releases))
      this.releases = r
      // Follow a new release if the year was on the latest one; otherwise keep the year if it is still offered.
      const years = targetYears(r)
      if (this.year === latest || !years.includes(this.year)) this.year = years.at(-1)!
    })
  }

  get projectName() {
    return this.project.trim() || this.zones?.fileName.replace(/\.[^.]+$/, '') || 'Untitled project'
  }

  /** Latest ACS release with block groups on the API. */
  get latestYear() {
    return Math.max(...acsBgYears(this.releases))
  }

  /** Target years on offer, from the first census with blocks to the latest ACS release. */
  get years() {
    return targetYears(this.releases)
  }

  /** Census, ACS release and Population Estimates year the current settings use. */
  get plan() {
    return runPlan(this.releases, this.year, this.options)
  }

  /** Census whose blocks and counts the current year uses. */
  get census() {
    return this.plan.census
  }

  /** Population Estimates year that can bring the census's counts to the target year (whether or not it is on). */
  get pepYear() {
    return pepYearFor(this.releases, this.census, this.year)
  }

  /** The last census before the target year: the default census. */
  get defaultCensus() {
    return lastCensus(this.releases, this.year)
  }

  /** Changes when the map's block and block-group layers must be read again. */
  get layerToken() {
    return `${this.zonesToken}|${this.census}|${this.plan.acsGeo ?? this.census}`
  }

  get hasKey() {
    return this.keyState === 'ok' || this.keyState === 'unverified'
  }

  get allDefs(): VariableDef[] {
    return [...CATALOG, ...this.mine]
  }

  /** Definitions that will be run: weight overrides, keyless substitutes and column naming applied. */
  get chosen(): VariableDef[] {
    return this.applyNaming(this.chosenRaw)
  }

  /** Output names after the prefix, suffix and Shapefile-safe options. */
  applyNaming(defs: VariableDef[]): VariableDef[] {
    const { prefix, suffix, shpSafe } = this.naming
    if (!prefix && !suffix && !shpSafe) return defs
    const clean = (s: string) => s.replace(/[^A-Za-z0-9_]/g, '')
    let names = defs.flatMap((d) => d.columns.map((c) => clean(prefix) + c.name + clean(suffix)))
    if (shpSafe) {
      const extras = defs.some((d) => d.shares || (d.dataset === 'acs5' && (d.moe || this.options.moe)))
      names = shortNames(names.map((n) => n.toUpperCase()), extras ? 7 : 10)
    }
    let i = 0
    return defs.map((d) => ({ ...d, columns: d.columns.map((c) => ({ ...c, name: names[i++] })) }))
  }

  /** A definition as this year's run reads it (an ACS version of a Decennial count outside census years). */
  forYear(d: VariableDef): VariableDef {
    return defForYear(d, this.census, this.year, this.plan.acs, this.options.censusYear) ?? d
  }

  /** The chosen definitions as this year's run reads them. */
  get effective(): VariableDef[] {
    return this.chosen.map((d) => this.forYear(d))
  }

  get chosenRaw(): VariableDef[] {
    const out: VariableDef[] = []
    for (const id of this.selected) {
      const d = this.allDefs.find((x) => x.id === id)
      if (!d || this.sourcesOff.includes(sourceOf(d))) continue
      if (needsKey(d) && !this.hasKey) {
        const sub = SUBSTITUTES[d.id] && KEYLESS.find((k) => k.id === SUBSTITUTES[d.id])
        if (sub) out.push(sub)
        continue
      }
      out.push(this.weights[d.id] ? { ...d, weight: this.weights[d.id] } : d)
    }
    return out
  }

  /** Selected definitions that cannot run without a key (and have no keyless stand-in). */
  get blocked(): VariableDef[] {
    if (this.hasKey) return []
    return this.selected
      .map((id) => this.allDefs.find((x) => x.id === id))
      .filter((d): d is VariableDef => !!d && !this.sourcesOff.includes(sourceOf(d)) && needsKey(d) && !SUBSTITUTES[d.id])
  }

  /** Share, margin-of-error and derived columns a definition adds. */
  extraColumns(d: VariableDef): string[] {
    const out: string[] = []
    const census = /^[A-Z]+\d+[A-Z]?$/.test(d.table) && (d.dataset === 'acs5' || d.dataset === 'dec')
    if (d.shares && census) for (const c of d.columns) if (!(c.terms.length === 1 && /(_001[EN]|^[A-Z]+\d{3}[A-Z]{0,2}001)$/.test(c.terms[0].v))) out.push(`${c.name}_SH`)
    if (d.dataset === 'acs5' && (d.moe || this.options.moe)) for (const c of d.columns) out.push(`${c.name}_M`)
    for (const f of d.derived ?? []) out.push(f.name)
    return out
  }

  get columnCount() {
    return columnCount(this.chosen) + this.chosen.reduce((n, d) => n + this.extraColumns(d).length, 0)
  }

  get runSig() {
    return JSON.stringify([this.zonesToken, this.year, this.hasKey, this.idField, this.keepFields, this.parentField, this.options, this.chosen.map((d) => [d.id, d.weight, d.columns, d.shares, d.moe])])
  }

  get stale() {
    return !this.result || this.resultSig !== this.runSig
  }

  get duplicateColumns(): string[] {
    const names = [...this.outKeep, this.idField, ...this.chosen.flatMap((d) => d.columns.map((c) => c.name))]
    return [...new Set(names.filter((n, i) => names.indexOf(n) !== i))]
  }

  get warnings(): string[] {
    const r = this.result
    if (!r) return []
    const w = [...r.notes]
    const o = this.outside
    if (o && o.pop + o.hu > 0) w.unshift(`${o.pop.toLocaleString()} people and ${o.hu.toLocaleString()} housing units sit in ${o.blocks.toLocaleString()} blocks outside every zone, in the counties read.`)
    for (const c of r.columns) if (c.unallocated > 0.5) w.push(`${c.name}: ${Math.round(c.unallocated).toLocaleString()} could not be split to blocks (block groups with zero weight).`)
    for (const p of r.parts) if (p.zonesOk < p.zones) w.push(`${p.label}: parts do not add up to the table total in ${p.zones - p.zonesOk} zones.`)
    if (this.overlaps.length) w.push(`${this.overlaps.length} pairs of zones overlap; blocks in the overlap count toward one zone only.`)
    return w
  }

  /** Original fields written to the output: the kept ones plus the parent zone field. */
  get outKeep(): string[] {
    const k = this.keepFields.filter((f) => f !== this.idField)
    return this.parentField && this.parentField !== this.idField && !k.includes(this.parentField) ? [this.parentField, ...k] : k
  }

  stepDone(s: Step): boolean {
    switch (s) {
      case 'zones':
        return !!this.zones
      case 'sources':
        return !!this.zones && this.step !== 'zones' && this.step !== 'start' && this.step !== 'sources'
      case 'variables':
        return !!this.result && !this.stale
      case 'review':
        return !!this.result && !this.stale && this.step === 'export'
      default:
        return false
    }
  }

  canGo(s: Step): boolean {
    if (s === 'start' || s === 'zones') return true
    if (!this.zones) return false
    if (s === 'export') return !!this.result && !this.stale
    return true
  }

  go(s: Step) {
    if (!this.canGo(s)) return
    this.step = s
    if (s === 'review' && this.stale && !this.running) this.run()
  }

  toast(kind: Toast['kind'], text: string, ms = 5000) {
    const id = ++this.#toastId
    this.toasts = [...this.toasts, { id, kind, text }]
    setTimeout(() => (this.toasts = this.toasts.filter((t) => t.id !== id)), ms)
  }

  // ------------------------------------------------------------ Zones

  async loadZones(files: File[]) {
    if (!files.length) return
    this.zonesBusy = true
    this.zonesError = ''
    try {
      const s = await importZones(files)
      const id = this.pendingRecipe?.idField && s.fields.some((f) => f.name === this.pendingRecipe!.idField) ? this.pendingRecipe.idField : (s.idCandidates[0] ?? s.fields[0]?.name ?? '')
      this.idField = id
      this.keepFields = (this.pendingRecipe?.keepFields ?? []).filter((k) => k !== id && s.fields.some((f) => f.name === k))
      this.pendingRecipe = null
      this.zones = s
      this.zonesToken++
      this.parentField = ''
      this.result = null
      this.outside = null
      this.highlight = null
      await this.refreshZoneGeo()
      this.step = 'zones'
      this.checkZones()
    } catch (e) {
      this.zonesError = String((e as Error)?.message ?? e)
    } finally {
      this.zonesBusy = false
    }
  }

  async refreshZoneGeo() {
    if (!this.zones) return
    const extra = this.zones.fields.map((f) => f.name).filter((n) => n !== this.idField).slice(0, 6)
    const gj = await zonesGeoJson(this.idField, extra)
    this.zoneArea = new Map(gj.features.map((f) => [Number(f.id), sphericalKm2(f.geometry)]))
    this.zonesGj = gj
  }

  get geoKey() {
    return `zones-${this.zonesToken}`
  }

  /** Repaired geometry and overlap checks, right after upload. */
  checkZones() {
    const token = this.zonesToken
    this.overlaps = []
    query(`SELECT _zid FROM zones WHERE _repaired`).then((r) => token === this.zonesToken && (this.repairedIds = r.map((x) => Number(x._zid))))
    findOverlaps()
      .then((o) => token === this.zonesToken && (this.overlaps = o))
      .catch(() => {})
  }

  /** Counties, the census's blocks and zone stats, read in the background after upload and when the census changes. */
  async readGeography() {
    if (!this.zones) return
    const token = this.zonesToken
    const census = this.census
    const current = () => token === this.zonesToken && census === this.census
    this.geo = null
    this.geoError = ''
    this.geoBusy = true
    this.zoneStats = new Map()
    try {
      const g = await prepareGeography(this.geoKey, this.zones.bbox, { census, progress: (stage, detail) => current() && (this.geoStage = detail ? `${stage} · ${detail}` : stage) })
      if (!current()) return
      const rows = await query(`SELECT * FROM ${zoneStatsTable(census)}`)
      const names = new Map(g.counties.map((c) => [c.state + c.county, c.name]))
      this.zoneStats = new Map(rows.map((r) => [Number(r._zid), { blocks: Number(r.blocks), bgs: Number(r.bgs), county: names.get(String(r.county5)) ?? String(r.county5), pop: Number(r.pop), hu: Number(r.hu) }]))
      this.geo = g
    } catch (e) {
      if (current()) this.geoError = String((e as Error)?.message ?? e)
    } finally {
      if (current()) this.geoBusy = false
    }
  }

  /**
   * Fill `avail` for the chosen Census variables: the release each uses in the year and the finest level the API has
   * values at, probed in a county (and tract) of the zones, or in Washington, DC before zones are loaded.
   */
  async checkAvailability(defs: VariableDef[], year: number, options: Pick<RunOptions, 'census' | 'pep' | 'censusYear'>, key: string, geo: Geography | null) {
    const runId = ++this.#availRun
    if (!key) {
      this.avail = {}
      return
    }
    let at: { state: string; county: string; tract?: string } = { state: '11', county: '001' }
    if (geo?.counties.length) {
      at = { state: geo.counties[0].state, county: geo.counties[0].county }
      // A tract only from blocks of the census this year uses (block probes are limited to one tract).
      if (geo.census === runPlan(this.releases, year, options).census) {
        const [r] = await query(`SELECT geoid FROM ${blocksTable(geo.census)} WHERE _zid IS NOT NULL ORDER BY pop DESC LIMIT 1`).catch(() => [])
        if (r) at = { state: String(r.geoid).slice(0, 2), county: String(r.geoid).slice(2, 5), tract: String(r.geoid).slice(5, 11) }
      }
    }
    const sigOf = (d: VariableDef) => JSON.stringify([year, options, at, d.dataset, d.table, d.columns, d.census ?? null, d.byCensus ?? null, d.acsYears ?? null, d.versions ?? null, d.inCensusYear ?? null, d.weight])
    const next: Record<string, Availability | null> = {}
    for (const d of defs) if (this.#availDone.has(sigOf(d))) next[d.id] = this.#availDone.get(sigOf(d))!
    this.avail = next
    for (const d of defs) {
      const sig = sigOf(d)
      if (this.#availDone.has(sig)) continue
      let a: Availability | null = null
      try {
        a = await availability(d, year, options, key, at)
        this.#availDone.set(sig, a)
      } catch {
        // Network trouble or a rejected key: no flag rather than a wrong one; checked again next time.
      }
      if (runId !== this.#availRun) return
      this.avail = { ...this.avail, [d.id]: a }
    }
  }

  /** Chosen variables that this year reads coarser than usual, or skips. */
  get flagged(): { d: VariableDef; a: Availability }[] {
    return this.chosenRaw.flatMap((d) => {
      const a = this.avail[d.id]
      return a?.flag ? [{ d, a }] : []
    })
  }

  /** Block internal points as GeoJSON for the map (outside = not in any zone). */
  async blocksGeoJson(): Promise<GeoJSON.FeatureCollection> {
    const census = this.result && !this.stale ? this.result.census : this.census
    await prepareGeography(this.geoKey, this.zones!.bbox, { census })
    const rows = await query(`SELECT geoid, ST_X(pt) AS x, ST_Y(pt) AS y, pop, hu, _zid IS NULL AS outside FROM ${blocksTable(census)}`)
    return {
      type: 'FeatureCollection',
      features: rows.map((r) => ({
        type: 'Feature',
        properties: { geoid: String(r.geoid), pop: Number(r.pop), hu: Number(r.hu), outside: !!r.outside },
        geometry: { type: 'Point', coordinates: [Number(r.x), Number(r.y)] },
      })),
    }
  }

  /** Block-group outlines for the map, in the geography of the year's ACS release. */
  async blockGroupsGeoJson(): Promise<GeoJSON.FeatureCollection> {
    const g = await prepareGeography(this.geoKey, this.zones!.bbox, { census: this.census })
    const table = await prepareBlockGroups(this.geoKey, g.counties, this.plan.acsGeo ?? this.census)
    const rows = await query(`SELECT bg, ST_AsGeoJSON(geom) AS gj FROM ${table}`)
    return {
      type: 'FeatureCollection',
      features: rows.map((r) => ({ type: 'Feature', properties: { bg: String(r.bg) }, geometry: JSON.parse(String(r.gj)) })),
    }
  }

  async loadSample() {
    this.zonesBusy = true
    try {
      const res = await fetch(new URL('samples/slco_tracts_2020.zip', document.baseURI))
      if (!res.ok) throw new Error(`Sample: HTTP ${res.status}`)
      const file = new File([await res.arrayBuffer()], 'slco_tracts_2020.zip')
      await this.loadZones([file])
    } catch (e) {
      this.zonesError = String((e as Error)?.message ?? e)
      this.zonesBusy = false
    }
  }

  async setIdField(f: string) {
    this.idField = f
    this.keepFields = this.keepFields.filter((k) => k !== f)
    await this.refreshZoneGeo()
  }

  get idUnique(): boolean {
    return !!this.zones?.fields.find((f) => f.name === this.idField)?.unique
  }

  // ------------------------------------------------------------ Key

  async checkKey() {
    const k = this.key.trim()
    if (!k) {
      this.keyState = 'none'
      saveKey('', false)
      return
    }
    this.keyState = 'checking'
    try {
      const ok = await verifyKey(k)
      this.keyState = ok ? 'ok' : 'bad'
      if (ok) saveKey(k, this.rememberKey)
    } catch {
      this.keyState = 'bad'
    }
  }

  setKey(k: string) {
    this.key = k
    this.keyState = k.trim() ? 'unverified' : 'none'
  }

  // ------------------------------------------------------------ Variables

  toggle(id: string, on?: boolean) {
    const has = this.selected.includes(id)
    const want = on ?? !has
    if (want && !has) this.selected = [...this.selected, id]
    if (!want && has) this.selected = this.selected.filter((s) => s !== id)
  }

  applyPreset(name: string) {
    this.selected = [...(PRESETS[name] ?? []), ...this.selected.filter((id) => this.mine.some((m) => m.id === id))]
  }

  saveCustom(def: VariableDef) {
    this.mine = [...this.mine.filter((d) => d.id !== def.id), def]
    saveMine(this.mine)
    this.toggle(def.id, true)
  }

  removeCustom(id: string) {
    this.mine = this.mine.filter((d) => d.id !== id)
    saveMine(this.mine)
    this.toggle(id, false)
  }

  openBuilder(def: VariableDef | null) {
    this.editing = def
    this.step = 'builder'
  }

  // ------------------------------------------------------------ Run

  async run() {
    if (!this.zones || this.running) return
    this.running = true
    this.runError = ''
    this.progress = []
    const sig = this.runSig
    try {
      const res = await runPipeline(
        {
          defs: this.chosen,
          year: this.year,
          key: this.hasKey ? this.key.trim() : '',
          bbox: this.zones.bbox,
          idField: this.idField,
          keepFields: this.outKeep,
          geoKey: this.geoKey,
          options: $state.snapshot(this.options),
        },
        (stage, detail) => (this.progress = [...this.progress, detail ? `${stage} · ${detail}` : stage]),
      )
      const [o] = await query(`SELECT count(*) AS n, sum(pop) AS pop, sum(hu) AS hu FROM ${blocksTable(res.census)} WHERE _zid IS NULL`)
      this.outside = { blocks: Number(o.n), pop: Number(o.pop ?? 0), hu: Number(o.hu ?? 0) }
      const desc = await query(`DESCRIBE SELECT * EXCLUDE (geom, _zid) FROM result`)
      this.resultCols = desc.map((d) => String(d.column_name))
      this.result = res
      this.resultSig = sig
      if (this.keyState === 'unverified') this.keyState = 'ok'
    } catch (e) {
      if (e instanceof KeyError) {
        this.keyState = 'bad'
        this.runError = 'The Census API did not accept the key. Check it on the Year & sources step.'
      } else {
        this.runError = String((e as Error)?.message ?? e)
      }
    } finally {
      this.running = false
    }
  }

  saveSelection(q: Saved) {
    this.selections = [...this.selections.filter((x) => x.name !== q.name), q]
    saveSelections(this.selections)
  }

  removeSelection(name: string) {
    this.selections = this.selections.filter((x) => x.name !== name)
    saveSelections(this.selections)
  }

  exportContext(): ExportContext | null {
    if (!this.result || !this.zones) return null
    return { defs: this.chosen, run: this.result, year: this.year, idField: this.idField, keepFields: this.outKeep, zoneFile: this.zones.fileName, parentField: this.parentField || undefined, checks: this.checkReport ?? undefined, selections: this.selections.map((x) => ({ ...x, count: this.selCounts[x.name] ?? 0 })) }
  }

  // ------------------------------------------------------------ Recipes

  recipe(): string {
    const ctx = this.exportContext()
    const prefs = { project: this.project.trim() || undefined, sourcesOff: this.sourcesOff, definitions: this.chosenRaw, selected: this.selected, weights: this.weights, options: this.options, naming: this.naming, parentField: this.parentField || undefined, selections: this.selections.length ? this.selections : undefined }
    if (ctx) return recipeJson(ctx, prefs)
    return JSON.stringify(
      {
        app: 'zone-data-studio',
        version: 1,
        created: new Date().toISOString(),
        year: this.year,
        zones: this.zones ? { file: this.zones.fileName, idField: this.idField, keepFields: this.keepFields } : null,
        ...prefs,
        variables: this.chosen,
      },
      null,
      2,
    )
  }

  async openRecipe(file: File) {
    try {
      const r = JSON.parse(await file.text())
      const raw: VariableDef[] = Array.isArray(r.definitions) ? r.definitions : r.variables
      if (!Array.isArray(raw)) throw new Error('This file is not a Zone Data Studio recipe.')
      const defs = raw.map(migrateDef)
      const custom = defs.filter((d) => d.custom)
      for (const d of custom) this.mine = [...this.mine.filter((m) => m.id !== d.id), d]
      saveMine(this.mine)
      const ids: string[] = Array.isArray(r.selected) ? r.selected : defs.map((d) => d.id)
      this.selected = ids.map((id) => Object.entries(SUBSTITUTES).find(([, v]) => v === id)?.[0] ?? id).filter((id) => this.allDefs.some((d) => d.id === id))
      if (r.weights) this.weights = r.weights
      if (typeof r.project === 'string') this.project = r.project
      if (Array.isArray(r.sourcesOff)) this.sourcesOff = r.sourcesOff.map((x: string) => (x === 'dec2020' ? 'dec' : x))
      if (Array.isArray(r.selections)) for (const x of r.selections) if (x && typeof x.name === 'string' && typeof x.sql === 'string') this.saveSelection({ name: x.name, sql: x.sql, builder: x.builder })
      if (r.options) this.options = { ...this.options, ...r.options }
      if (r.naming) this.naming = { ...this.naming, ...r.naming }
      if (Number.isFinite(r.year)) this.year = Math.min(Math.max(r.year, this.years[0]), this.latestYear)
      if (r.zones?.idField) {
        if (this.zones && this.zones.fields.some((f) => f.name === r.zones.idField)) this.idField = r.zones.idField
        else this.pendingRecipe = { idField: r.zones.idField, keepFields: r.zones.keepFields }
      }
      this.toast('ok', `Recipe loaded: ${this.selected.length} variables, ${this.year}.${this.zones ? '' : ' Now add the zones.'}`)
    } catch (e) {
      this.toast('bad', String((e as Error)?.message ?? e))
    }
  }
}

export const app = new AppState()

/** Download text or bytes as a file. */
export function saveFile(data: BlobPart, name: string, type = 'application/octet-stream') {
  const url = URL.createObjectURL(new Blob([data], { type }))
  const a = Object.assign(document.createElement('a'), { href: url, download: name })
  document.body.append(a)
  a.click()
  a.remove()
  setTimeout(() => URL.revokeObjectURL(url), 30_000)
}

export const fmtNum = (n: number | null | undefined, digits = 0) =>
  n == null || !Number.isFinite(n) ? '–' : n.toLocaleString('en-US', { maximumFractionDigits: digits, minimumFractionDigits: 0 })

export const compactNum = (n: number) =>
  Math.abs(n) >= 1e6 ? `${+(n / 1e6).toFixed(1)}M` : Math.abs(n) >= 1e3 ? `${+(n / 1e3).toFixed(1)}k` : `${+n.toFixed(n < 10 ? 1 : 0)}`
