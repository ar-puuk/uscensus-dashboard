import { getJson } from './fetcher'

const BASE = 'https://nces.ed.gov/opengis/rest/services/K12_School_Locations'
/** School years published as EDGE_ADMINDATA_PUBLICSCH_<YYZZ>. */
export const NCES_YEARS = [2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025]

/** The spring year of the latest school year at or before the target year (2024 → 2023–24). */
export function schoolYearFor(target: number): number {
  return [...NCES_YEARS].reverse().find((y) => y <= target) ?? NCES_YEARS[0]
}
export const schoolYearLabel = (spring: number) => `${spring - 1}–${String(spring).slice(2)}`
const code = (spring: number) => `${String(spring - 1).slice(2)}${String(spring).slice(2)}`

export const NCES_FIELDS = ['NCESSCH', 'SCH_NAME', 'TOTAL', 'FTE', 'PK', 'KG', 'G01', 'G02', 'G03', 'G04', 'G05', 'G06', 'G07', 'G08', 'G09', 'G10', 'G11', 'G12', 'LATCOD', 'LONCOD']

interface ArcResponse {
  layers?: { id: number }[]
  features?: { attributes: Record<string, string | number | null> }[]
  exceededTransferLimit?: boolean
  error?: { message: string }
}

export type School = Record<string, number | string> & { lon: number; lat: number }

/** Public schools with enrollment and FTE teachers inside the bounding box, for one school year. */
export async function publicSchools(spring: number, bbox: [number, number, number, number]): Promise<School[]> {
  const svc = `${BASE}/EDGE_ADMINDATA_PUBLICSCH_${code(spring)}/MapServer`
  const meta = await getJson<ArcResponse>(`${svc}?f=json`)
  const layer = meta.layers?.[0]?.id ?? 0
  const out: School[] = []
  const page = 2000
  for (let offset = 0; ; offset += page) {
    const url =
      `${svc}/${layer}/query?where=1%3D1&geometry=${bbox.join(',')}&geometryType=esriGeometryEnvelope&inSR=4326` +
      `&spatialRel=esriSpatialRelIntersects&outFields=${NCES_FIELDS.join(',')}&returnGeometry=false` +
      `&orderByFields=NCESSCH&resultOffset=${offset}&resultRecordCount=${page}&f=json`
    const res = await getJson<ArcResponse>(url)
    if (res.error) throw new Error(`NCES: ${res.error.message}`)
    for (const f of res.features ?? []) {
      const a = f.attributes
      const s: School = { lon: Number(a.LONCOD), lat: Number(a.LATCOD) } as School
      for (const k of NCES_FIELDS) {
        const v = a[k]
        // NCES codes missing or not-applicable values as negatives.
        if (k === 'NCESSCH' || k === 'SCH_NAME') s[k] = String(v ?? '')
        else s[k] = typeof v === 'number' && v > 0 ? v : 0
      }
      out.push(s)
    }
    if (!res.exceededTransferLimit && (res.features?.length ?? 0) < page) break
  }
  return out
}

/** Location-only layers: private schools (PSS, every other year) and colleges (IPEDS). Counted, not weighted. */
export type PointLayer = 'private' | 'college'
const POINT_LAYERS: Record<PointLayer, { folder: string; prefix: string; years: number[]; name: string }> = {
  private: { folder: 'K12_School_Locations', prefix: 'EDGE_GEOCODE_PRIVATESCH_', years: [2016, 2018, 2020, 2022, 2024], name: 'NCES private schools (PSS)' },
  college: { folder: 'Postsecondary_School_Locations', prefix: 'EDGE_GEOCODE_POSTSECONDARYSCH_', years: [2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025, 2026], name: 'NCES postsecondary (IPEDS)' },
}

export function pointLayerYear(kind: PointLayer, target: number): number {
  const ys = POINT_LAYERS[kind].years
  return [...ys].reverse().find((y) => y <= target) ?? ys[0]
}
export const pointLayerName = (kind: PointLayer) => POINT_LAYERS[kind].name

/** Locations in a layer inside the bounding box. Each point carries COUNT = 1, so a column can count them. */
export async function layerPoints(kind: PointLayer, spring: number, bbox: [number, number, number, number]): Promise<School[]> {
  const L = POINT_LAYERS[kind]
  // PSS services are named by the two school years in full (1516, 1718 ...), the 2015–16 one with an underscore.
  const svcCode = kind === 'private' && spring === 2016 ? '15_16' : code(spring)
  const svc = `https://nces.ed.gov/opengis/rest/services/${L.folder}/${L.prefix}${svcCode}/MapServer`
  const out: School[] = []
  const page = 2000
  for (let offset = 0; ; offset += page) {
    const url =
      `${svc}/0/query?where=1%3D1&geometry=${bbox.join(',')}&geometryType=esriGeometryEnvelope&inSR=4326` +
      `&spatialRel=esriSpatialRelIntersects&outFields=OBJECTID,NAME,LAT,LON&returnGeometry=false` +
      `&orderByFields=OBJECTID&resultOffset=${offset}&resultRecordCount=${page}&f=json`
    const res = await getJson<ArcResponse>(url)
    if (res.error) throw new Error(`NCES: ${res.error.message}`)
    for (const f of res.features ?? []) {
      const a = f.attributes
      out.push({ NCESSCH: String(a.OBJECTID), SCH_NAME: String(a.NAME ?? ''), COUNT: 1, lon: Number(a.LON), lat: Number(a.LAT) } as School)
    }
    if (!res.exceededTransferLimit && (res.features?.length ?? 0) < page) break
  }
  return out
}
