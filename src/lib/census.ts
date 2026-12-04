import { chunk, getJson, KeyError } from './fetcher'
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

/** Dataset path for a target year. */
export const acsPath = (year: number) => `${year}/acs/acs5`
export const DEC_PATH = '2020/dec/dhc'

/** Latest ACS 5-year release on the API, probed from metadata (no key needed). */
export async function latestAcsYear(from = new Date().getFullYear()): Promise<number> {
  for (let y = from; y > from - 4; y--) {
    try {
      await getJson(`${API}/${acsPath(y)}.json`)
      return y
    } catch {
      /* not released yet */
    }
  }
  return from - 2
}

export interface CensusVariable {
  name: string
  label: string
  concept: string
}

/** Variables of one table (group), estimates only, in table order. No key needed. */
export async function groupVariables(path: string, group: string): Promise<CensusVariable[]> {
  const meta = await getJson<{ variables: Record<string, { label: string; concept?: string }> }>(`${API}/${path}/groups/${group}.json`)
  return Object.entries(meta.variables)
    .filter(([name]) => /_\d{3}[EN]$/.test(name))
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

/**
 * Fetch variables for every block group (ACS) or block (Decennial) in the given counties.
 * Returns rows keyed by full GEOID. The API allows 50 variables per request, so wide requests are split.
 */
export async function fetchSmallArea(
  path: string,
  level: 'block group' | 'block',
  vars: string[],
  counties: CountyRef[],
  key: string,
  onProgress?: (done: number, total: number) => void,
): Promise<Map<string, Record<string, number>>> {
  const out = new Map<string, Record<string, number>>()
  const parts = chunk([...new Set(vars)], 48)
  const jobs = counties.flatMap((c) => parts.map((p) => ({ c, p })))
  let done = 0
  // Requests run a few at a time to stay polite to the API.
  const run = async ({ c, p }: { c: CountyRef; p: string[] }) => {
    const url =
      `${API}/${path}?get=${p.join(',')}` +
      `&for=${encodeURIComponent(level)}:*&in=state:${c.state}&in=county:${c.county}&in=tract:*&key=${key}`
    const rows = await getJson<string[][]>(url).catch(async (e) => {
      throw await asKeyError(e)
    })
    const [head, ...body] = rows
    const idx = (n: string) => head.indexOf(n)
    const geoCols = level === 'block' ? ['state', 'county', 'tract', 'block'] : ['state', 'county', 'tract', 'block group']
    for (const r of body) {
      const geoid = geoCols.map((g) => r[idx(g)]).join('')
      const rec = out.get(geoid) ?? {}
      for (const v of p) {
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
  return out
}

export interface PepScale {
  vintage: number
  /** Estimate year used (July 1). */
  year: number
  /** Population growth since April 2020, by 5-digit county FIPS. */
  factors: Map<string, number>
}

/**
 * County population growth from April 1, 2020 to July 1 of the target year, from the Population Estimates Program
 * (the "charv" characteristics dataset). Newer vintages are tried first. Rows are reduced to the largest value per
 * county, year and month, which is the all-ages, all-groups total whatever breakdown rows the API includes.
 */
export async function pepFactors(counties: CountyRef[], target: number, key: string): Promise<PepScale> {
  const states = [...new Set(counties.map((c) => c.state))]
  let lastErr: unknown = null
  for (let vintage = Math.min(target, new Date().getFullYear()); vintage >= 2021; vintage--) {
    try {
      const factors = new Map<string, number>()
      const year = Math.min(target, vintage)
      for (const st of states) {
        const rows = await getJson<string[][]>(`${API}/${vintage}/pep/charv?get=POP,YEAR,MONTH&for=county:*&in=state:${st}&key=${key}`).catch(async (e) => {
          throw await asKeyError(e)
        })
        const [head, ...body] = rows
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
