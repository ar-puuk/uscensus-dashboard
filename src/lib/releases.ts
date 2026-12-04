import { getJson } from './fetcher'

/**
 * What the Census API has published, read from its own metadata (no key needed): the dataset catalog at
 * api.census.gov/data.json, plus each ACS release's geography list to see whether it reaches block groups.
 * The summary is kept in this browser for a day; until it is read, the app uses the last summary or the defaults.
 */
export interface Releases {
  /** ACS 5-year releases, and whether each one has block-group data on the API. */
  acs: { year: number; bg: boolean }[]
  /** Decennial censuses with block-level data on the API and blocks on TIGERweb. */
  censuses: number[]
  /** July 1 county Population Estimates on the API, by the census they start from. */
  pep: Record<number, number[]>
  /** When this summary was read; empty for the built-in defaults. */
  checked: string
}

const API = 'https://api.census.gov/data'
const STORE = 'zds.releases'
const DAY = 24 * 3600 * 1000

/** Decennial datasets with block-level tables, by census year. */
export const DEC_DATASET: Record<number, { path: string; name: string }> = {
  2010: { path: '2010/dec/sf1', name: 'SF1' },
  2020: { path: '2020/dec/dhc', name: 'DHC' },
}
/** Censuses TIGERweb serves blocks and block groups for. */
const TIGER_CENSUSES = [2010, 2020]

const range = (a: number, b: number) => Array.from({ length: Math.max(0, b - a + 1) }, (_, i) => a + i)

export const DEFAULT_RELEASES: Releases = {
  acs: range(2009, 2024).map((year) => ({ year, bg: year >= 2013 })),
  censuses: [2010, 2020],
  pep: { 2010: range(2011, 2019), 2020: range(2021, 2024) },
  checked: '',
}

function stored(): Releases | null {
  try {
    const r = JSON.parse(localStorage.getItem(STORE) ?? 'null') as Releases | null
    return r?.acs?.length && r.censuses?.length ? r : null
  } catch {
    return null
  }
}

/** The best summary available right now, without waiting for the network. */
export const cachedReleases = (): Releases => stored() ?? DEFAULT_RELEASES

let pending: Promise<Releases> | null = null

/** Current summary: the stored one when it is less than a day old, else read again from the API's metadata. */
export function loadReleases(force = false): Promise<Releases> {
  const s = stored()
  if (!force && s && Date.now() - Date.parse(s.checked) < DAY) return Promise.resolve(s)
  pending ??= readReleases()
    .then((r) => {
      try {
        localStorage.setItem(STORE, JSON.stringify(r))
      } catch {
        /* storage full or private mode */
      }
      return r
    })
    .catch(() => s ?? DEFAULT_RELEASES)
    .finally(() => (pending = null))
  return pending
}

interface CatalogEntry {
  c_vintage?: number
  c_dataset?: string[]
  c_isAvailable?: boolean
}

async function readReleases(): Promise<Releases> {
  // The catalog changes when something is released, so it is never served from the long-lived response cache.
  const cat = await getJson<{ dataset: CatalogEntry[] }>(`${API}.json`, { cache: false })
  const has = (a: string, b: string) =>
    cat.dataset
      .filter((d) => d.c_dataset?.[0] === a && d.c_dataset?.[1] === b && d.c_isAvailable !== false && Number.isFinite(d.c_vintage))
      .map((d) => d.c_vintage!)
      .sort((x, y) => x - y)

  // A published release's geography list does not change, so those are cached for good.
  const acsYears = has('acs', 'acs5')
  const acs = await Promise.all(
    acsYears.map(async (year) => {
      try {
        const g = await getJson<{ fips?: { name: string }[] }>(`${API}/${year}/acs/acs5/geography.json`)
        return { year, bg: !!g.fips?.some((f) => f.name === 'block group') }
      } catch {
        return { year, bg: year >= 2013 }
      }
    }),
  )

  const dec = new Set([...has('dec', 'sf1'), ...has('dec', 'dhc')])
  const censuses = TIGER_CENSUSES.filter((c) => dec.has(c) && DEC_DATASET[c])

  // Population Estimates: the 2010s series (vintage 2019 "population", dated from the 2010 census) and the 2020s
  // series ("charv" vintages, dated from the 2020 census).
  const pop = has('pep', 'population').filter((v) => v <= 2019)
  const charv = has('pep', 'charv').filter((v) => v >= 2021)
  const pep: Releases['pep'] = {}
  if (pop.length) pep[2010] = range(2011, pop.at(-1)!)
  if (charv.length) pep[2020] = range(2021, charv.at(-1)!)

  if (!acs.some((a) => a.bg) || !censuses.length) throw new Error('The Census API catalog looks incomplete.')
  return { acs, censuses, pep, checked: new Date().toISOString() }
}

// ------------------------------------------------------------ Rules that follow from a summary

/** ACS releases with block groups. */
export const acsBgYears = (r: Releases) => r.acs.filter((a) => a.bg).map((a) => a.year)

/**
 * The ACS release a target year uses: that year's, or the nearest earlier one, from the first census's decade on
 * (releases before 2010 are on 2000 geography, which TIGERweb no longer serves).
 */
export function acsFor(r: Releases, year: number): number | null {
  const ys = r.acs.map((a) => a.year).filter((y) => y >= r.censuses[0] && y <= year)
  return ys.length ? ys.at(-1)! : null
}

/** True when an ACS release has block groups on the API; otherwise it is read by tract. */
export const acsHasBg = (r: Releases, acsYear: number) => !!r.acs.find((a) => a.year === acsYear)?.bg

/** ACS tables use the census geography of their decade: 2013–2019 releases are on 2010 block groups. */
export const acsGeography = (acsYear: number) => Math.floor(acsYear / 10) * 10

/** The last census at or before a year (the earliest one for years before every census). */
export function lastCensus(r: Releases, year: number): number {
  const before = r.censuses.filter((c) => c <= year)
  return before.length ? before.at(-1)! : r.censuses[0]
}

/** The census a run uses: the user's choice, or the last one before the target year. */
export function censusFor(r: Releases, year: number, choice: 'last' | number): number {
  return choice !== 'last' && r.censuses.includes(choice) ? choice : lastCensus(r, year)
}

/** Population Estimates year that brings a census to the target year, or null when there is none. */
export function pepYearFor(r: Releases, census: number, year: number): number | null {
  if (year <= census) return null
  const all = r.pep[census] ?? []
  // A series stops at the next census; only the latest census's series is used for years it has not reached yet.
  if (!all.length || (year > all.at(-1)! && census < Math.max(...r.censuses))) return null
  const ys = all.filter((y) => y <= year)
  return ys.length ? ys.at(-1)! : null
}

/** Years a target can be set to: from the first census with blocks to the latest ACS release with block groups. */
export function targetYears(r: Releases): number[] {
  const last = Math.max(...acsBgYears(r))
  return range(Math.min(r.censuses[0], ...acsBgYears(r)), last)
}
