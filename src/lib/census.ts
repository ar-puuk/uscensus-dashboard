import { chunk, getJson, KeyError } from './fetcher'
import { DEC_DATASET } from './releases'
import type { CountyRef } from './types'

const API = 'https://api.census.gov/data'
const KEY_STORE = 'zds.censusKey'

export const KEY_SIGNUP = 'https://api.census.gov/data/key_signup.html'

export function loadKey(): string {
  try {
    return localStorage.getItem(KEY_STORE) ?? ''
  } catch {
    return ''
  }
}

export function saveKey(key: string, remember: boolean): void {
  try {
    if (remember && key) localStorage.setItem(KEY_STORE, key)
    else localStorage.removeItem(KEY_STORE)
  } catch {
    /* private mode */
  }
}

/**
 * A rejected key comes back as a redirect without CORS headers, which a browser reports as a network error.
 * If the API's metadata (which needs no key) still answers, the key is what failed.
 */
async function asKeyError(e: unknown): Promise<unknown> {
  if (e instanceof KeyError || !(e instanceof TypeError)) return e
  try {
    await getJson(`${API}/${DEC_PATH}.json`)
    return new KeyError('invalid')
  } catch {
    return e
  }
}

/** Check a key with the smallest possible request. */
export async function verifyKey(key: string): Promise<boolean> {
  if (!/^[0-9a-f]{40}$/i.test(key.trim())) return false
  try {
    const rows = await getJson<string[][]>(`${API}/2020/dec/dhc?get=P1_001N&for=state:11&key=${key.trim()}`, { cache: false })
    return Array.isArray(rows) && rows.length > 1
  } catch (e) {
    const err = await asKeyError(e)
    if (err instanceof KeyError) return false
    throw err
  }
}

/** Dataset path of an ACS 5-year release. */
export const acsPath = (year: number) => `${year}/acs/acs5`
const DEC_PATH = DEC_DATASET[2020].path
/** Dataset path of a census's block-level Decennial tables (2010 SF1, 2020 DHC). */
export const decPath = (census: number) => DEC_DATASET[census]?.path ?? DEC_PATH

/**
 * Code of a table's line. ACS and 2020 DHC lines are `<table>_<nnn><E|N>` (B19001_002E, H9_002N); 2010 SF1 lines are
 * the table letters, the number padded to three digits, any suffix letter, then the line (H13 → H013002, P12A → P012A002).
 */
export function lineVar(dataset: 'acs5' | 'dec', census: number, table: string, line: number): string {
  const n = String(line).padStart(3, '0')
  if (dataset === 'acs5') return `${table}_${n}E`
  if (census >= 2020) return `${table}_${n}N`
  const m = table.match(/^([A-Z]+)(\d+)([A-Z]*)$/)
  return m ? `${m[1]}${m[2].padStart(3, '0')}${m[3]}${n}` : `${table}${n}`
}

/** Households (occupied housing units) per block, used as the households weight. */
export const householdsVar = (census: number) => lineVar('dec', census, census >= 2020 ? 'H9' : 'H13', 1)

/** Group-quarters population per block, used as the group-quarters weight. */
export const groupQuartersVar = (census: number) => (census >= 2020 ? 'P18_001N' : 'P042001')

/** True for a variable code that is a table line (an estimate or count), not an annotation or a margin. */
export const isLine = (name: string) => /_\d{3}[EN]$/.test(name) || /^[A-Z]+\d{3}[A-Z]{0,2}\d{3}$/.test(name)

export interface CensusVariable {
  name: string
  label: string
  concept: string
}

/** Variables of one table (group), estimates only, in table order. No key needed. */
export async function groupVariables(path: string, group: string): Promise<CensusVariable[]> {
  const meta = await getJson<{ variables: Record<string, { label: string; concept?: string }> }>(`${API}/${path}/groups/${group}.json`)
  return Object.entries(meta.variables)
    .filter(([name]) => isLine(name))
    .map(([name, v]) => ({ name, label: v.label, concept: v.concept ?? '' }))
    .sort((a, b) => a.name.localeCompare(b.name))
}

export interface CensusGroup {
  name: string
  description: string
}

/** All tables of a dataset, for search. No key needed. */
export async function listGroups(path: string): Promise<CensusGroup[]> {
  const meta = await getJson<{ groups: { name: string; description: string }[] }>(`${API}/${path}/groups.json`)
  return meta.groups.map((g) => ({ name: g.name, description: g.description }))
}

/** Geographic levels a table can be published at, finest first. */
export type Level = 'block' | 'block group' | 'tract' | 'county' | 'state'

const GEO_COLS: Record<Level, string[]> = {
  block: ['state', 'county', 'tract', 'block'],
  'block group': ['state', 'county', 'tract', 'block group'],
  tract: ['state', 'county', 'tract'],
  county: ['state', 'county'],
  state: ['state'],
}

/** The `for`/`in` part of a request for every unit of a level in a county (one tract, when given). */
function geoQuery(level: Level, c: { state: string; county: string }, tract = '*'): string {
  if (level === 'state') return `&for=state:${c.state}`
  if (level === 'county') return `&for=county:${c.county}&in=state:${c.state}`
  if (level === 'tract') return `&for=tract:*&in=state:${c.state}&in=county:${c.county}`
  return `&for=${encodeURIComponent(level)}:*&in=state:${c.state}&in=county:${c.county}&in=tract:${tract}`
}

/** Census table (group) a line belongs to: B19001_002E → B19001, H9_002N → H9, H013002 → H13, P012A002 → P12A. */
export function tableOfVar(v: string): string {
  const u = v.match(/^([A-Z0-9]+)_\d{3}[EMN]$/)
  if (u) return u[1]
  const m = v.match(/^([A-Z]+)(\d{3})([A-Z]{0,2})\d{3}$/)
  return m ? `${m[1]}${Number(m[2])}${m[3]}` : v
}

/**
 * Lines a release does not have, from its table metadata (no key needed): a table that is not in that year's
 * release, or lines it no longer has. Tables whose metadata cannot be read are assumed present.
 */
export async function missingVars(path: string, vars: string[]): Promise<string[]> {
  const byTable = new Map<string, string[]>()
  for (const v of new Set(vars)) byTable.set(tableOfVar(v), [...(byTable.get(tableOfVar(v)) ?? []), v])
  const out: string[] = []
  await Promise.all(
    [...byTable].map(async ([table, vs]) => {
      try {
        const meta = await getJson<{ variables: Record<string, unknown> }>(`${API}/${path}/groups/${table}.json`)
        for (const v of vs) if (!(v in meta.variables)) out.push(v)
      } catch (e) {
        if ((e as Error).name === 'NotFound') out.push(...vs)
      }
    }),
  )
  return out
}

/**
 * The finest level, from `levels` (finest first), at which a release publishes a line, probed in one county (and
 * one tract, for block groups and blocks): a table not published at a level comes back as nulls there. Null when it
 * has values at none of them. Responses are cached like any other, so a probe is read once.
 */
export async function lineLevel(
  path: string,
  levels: Level[],
  v: string,
  at: { state: string; county: string; tract?: string },
  key: string,
): Promise<Level | null> {
  for (const level of levels) {
    // One tract only for blocks: block groups may be in another decade's tracts (ACS 2013–2019 on 2010 geography).
    const url = `${API}/${path}?get=${v}${geoQuery(level, at, level === 'block' ? (at.tract ?? '*') : '*')}${key ? `&key=${key}` : ''}`
    const rows = await getJson<(string | null)[][]>(url).catch(async (e) => {
      throw await asKeyError(e)
    })
    if (rows.slice(1).some((r) => r[0] !== null && Number(r[0]) > -100000000)) return level
  }
  return null
}

/**
 * Fetch variables for every tract or block group (ACS) or block (Decennial) in the given counties.
 * Returns rows keyed by full GEOID. The API allows 50 variables per request, so wide requests are split.
 * Variables that came back empty everywhere (an ACS table published only by tract, asked for by block group) are
 * added to `empty` when it is given.
 */
export async function fetchSmallArea(
  path: string,
  level: Level,
  vars: string[],
  counties: CountyRef[],
  key: string,
  onProgress?: (done: number, total: number) => void,
  empty?: Set<string>,
): Promise<Map<string, Record<string, number>>> {
  const seen = new Set<string>()
  const out = new Map<string, Record<string, number>>()
  const parts = chunk([...new Set(vars)], 48)
  const jobs = counties.flatMap((c) => parts.map((p) => ({ c, p })))
  let done = 0
  // Requests run a few at a time to stay polite to the API.
  const run = async ({ c, p }: { c: CountyRef; p: string[] }) => {
    const url = `${API}/${path}?get=${p.join(',')}${geoQuery(level, c)}&key=${key}`
    const rows = await getJson<string[][]>(url).catch(async (e) => {
      throw await asKeyError(e)
    })
    const [head, ...body] = rows
    const idx = (n: string) => head.indexOf(n)
    const geoCols = GEO_COLS[level]
    for (const r of body) {
      const geoid = geoCols.map((g) => r[idx(g)]).join('')
      const rec = out.get(geoid) ?? {}
      for (const v of p) {
        if (r[idx(v)] !== null) seen.add(v)
        const n = Number(r[idx(v)])
        // The API uses large negative sentinels for suppressed or unavailable values.
        rec[v] = Number.isFinite(n) && n > -100000000 ? n : 0
      }
      out.set(geoid, rec)
    }
    onProgress?.(++done, jobs.length)
  }
  const queue = [...jobs]
  await Promise.all(
    Array.from({ length: Math.min(4, queue.length) }, async () => {
      while (queue.length) await run(queue.shift()!)
    }),
  )
  if (empty) for (const v of new Set(vars)) if (!seen.has(v)) empty.add(v)
  return out
}

export interface PepScale {
  vintage: number
  /** Estimate year used (July 1). */
  year: number
  /** Population growth since the census (April 1), by 5-digit county FIPS. */
  factors: Map<string, number>
}

/**
 * County population growth from a census (April 1) to July 1 of the target year, from the Population Estimates
 * Program: for the 2010 census the vintage 2019 series (DATE_CODE 1 is the census count, 3 + k is July 2010 + k),
 * for the 2020 census the "charv" characteristics vintages, newest first. In charv, rows are reduced to the largest
 * value per county, year and month, which is the all-ages, all-groups total whatever breakdown rows the API includes.
 */
export async function pepFactors(counties: CountyRef[], census: number, target: number, key: string): Promise<PepScale> {
  const states = [...new Set(counties.map((c) => c.state))]
  const read = (url: string) =>
    getJson<string[][]>(url).catch(async (e) => {
      throw await asKeyError(e)
    })
  if (census === 2010) {
    const year = Math.min(target, 2019)
    const factors = new Map<string, number>()
    for (const st of states) {
      const [head, ...body] = await read(`${API}/2019/pep/population?get=POP,DATE_CODE&for=county:*&in=state:${st}&key=${key}`)
      const ix = (n: string) => head.indexOf(n)
      const by = new Map<string, number>()
      for (const r of body) by.set(`${r[ix('state')]}${r[ix('county')]}|${r[ix('DATE_CODE')]}`, Number(r[ix('POP')]) || 0)
      for (const c of counties.filter((c) => c.state === st)) {
        const fips = c.state + c.county
        const base = by.get(`${fips}|1`)
        const now = by.get(`${fips}|${3 + year - 2010}`)
        if (base && now) factors.set(fips, Math.min(2, Math.max(0.5, now / base)))
      }
    }
    if (!factors.size) throw new Error(`Population Estimates vintage 2019 has no ${year} county rows.`)
    return { vintage: 2019, year, factors }
  }
  let lastErr: unknown = null
  for (let vintage = Math.min(target, new Date().getFullYear()); vintage >= 2021; vintage--) {
    try {
      const factors = new Map<string, number>()
      const year = Math.min(target, vintage)
      for (const st of states) {
        const [head, ...body] = await read(`${API}/${vintage}/pep/charv?get=POP,YEAR,MONTH&for=county:*&in=state:${st}&key=${key}`)
        const ix = (n: string) => head.indexOf(n)
        const best = new Map<string, number>()
        for (const r of body) {
          const k = `${r[ix('state')]}${r[ix('county')]}|${Number(r[ix('YEAR')])}|${Number(r[ix('MONTH')])}`
          best.set(k, Math.max(best.get(k) ?? 0, Number(r[ix('POP')]) || 0))
        }
        for (const c of counties.filter((c) => c.state === st)) {
          const fips = c.state + c.county
          const base = best.get(`${fips}|2020|4`)
          const now = best.get(`${fips}|${year}|7`)
          if (base && now) factors.set(fips, Math.min(2, Math.max(0.5, now / base)))
        }
      }
      if (!factors.size) throw new Error(`Population Estimates vintage ${vintage} has no ${year} county rows.`)
      return { vintage, year, factors }
    } catch (e) {
      if (e instanceof KeyError) throw e
      lastErr = e
    }
  }
  throw lastErr ?? new Error('No Population Estimates release found.')
}

/** State names by FIPS code, for labels. */
export const STATE_NAMES: Record<string, string> = {
  '01': 'Alabama', '02': 'Alaska', '04': 'Arizona', '05': 'Arkansas', '06': 'California', '08': 'Colorado', '09': 'Connecticut', '10': 'Delaware',
  '11': 'District of Columbia', '12': 'Florida', '13': 'Georgia', '15': 'Hawaii', '16': 'Idaho', '17': 'Illinois', '18': 'Indiana', '19': 'Iowa',
  '20': 'Kansas', '21': 'Kentucky', '22': 'Louisiana', '23': 'Maine', '24': 'Maryland', '25': 'Massachusetts', '26': 'Michigan', '27': 'Minnesota',
  '28': 'Mississippi', '29': 'Missouri', '30': 'Montana', '31': 'Nebraska', '32': 'Nevada', '33': 'New Hampshire', '34': 'New Jersey',
  '35': 'New Mexico', '36': 'New York', '37': 'North Carolina', '38': 'North Dakota', '39': 'Ohio', '40': 'Oklahoma', '41': 'Oregon',
  '42': 'Pennsylvania', '44': 'Rhode Island', '45': 'South Carolina', '46': 'South Dakota', '47': 'Tennessee', '48': 'Texas', '49': 'Utah',
  '50': 'Vermont', '51': 'Virginia', '53': 'Washington', '54': 'West Virginia', '55': 'Wisconsin', '56': 'Wyoming', '72': 'Puerto Rico',
}
