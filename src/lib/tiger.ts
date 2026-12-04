import { getJson } from './fetcher'
import type { CountyRef } from './types'

const TIGER = 'https://tigerweb.geo.census.gov/arcgis/rest/services/TIGERweb/tigerWMS_Census2020/MapServer'
const LAYER_BLOCKS = 10
const LAYER_COUNTIES = 82

type Bbox = [number, number, number, number]
const envelope = (b: Bbox) =>
  `geometry=${b.join(',')}&geometryType=esriGeometryEnvelope&inSR=4326&spatialRel=esriSpatialRelIntersects`

interface ArcResponse {
  features?: { attributes: Record<string, string | number | null> }[]
  exceededTransferLimit?: boolean
  error?: { message: string }
}

/** Counties that intersect a polygon (the zones' convex hull, lon/lat rings) or, failing that, a bounding box. */
export async function countiesFor(hull: number[][][] | null, bbox: Bbox): Promise<CountyRef[]> {
  const geom = hull
    ? `geometry=${encodeURIComponent(JSON.stringify({ rings: hull, spatialReference: { wkid: 4326 } }))}&geometryType=esriGeometryPolygon&inSR=4326&spatialRel=esriSpatialRelIntersects`
    : envelope(bbox)
  const url = `${TIGER}/${LAYER_COUNTIES}/query?${geom}&outFields=STATE,COUNTY,NAME&returnGeometry=true&outSR=4326&maxAllowableOffset=0.002&f=geojson`
  const res = await getJson<GeoJSON.FeatureCollection & { error?: { message: string } }>(url)
  if (res.error) throw new Error(`TIGERweb: ${res.error.message}`)
  return (res.features ?? [])
    .map((f) => ({
      state: String(f.properties?.STATE),
      county: String(f.properties?.COUNTY),
      name: String(f.properties?.NAME),
      geometry: f.geometry,
    }))
    .sort((a, b) => (a.state + a.county).localeCompare(b.state + b.county))
}

export interface BlockPoint {
  geoid: string
  pop: number
  hu: number
  aland: number
  lon: number
  lat: number
}

/**
 * All 2020 blocks of one county: internal point plus population and housing-unit counts. Geometry is not requested;
 * zones are matched by each block's internal point. Whole counties are read so that block-group weights are complete.
 */
export async function blockPoints(c: CountyRef): Promise<BlockPoint[]> {
  const out: BlockPoint[] = []
  const page = 50000
  for (let offset = 0; ; offset += page) {
    const url =
      `${TIGER}/${LAYER_BLOCKS}/query?where=${encodeURIComponent(`STATE='${c.state}' AND COUNTY='${c.county}'`)}` +
      `&outFields=GEOID,POP100,HU100,AREALAND,INTPTLAT,INTPTLON&returnGeometry=false` +
      `&orderByFields=GEOID&resultOffset=${offset}&resultRecordCount=${page}&f=json`
    const res = await getJson<ArcResponse>(url)
    if (res.error) throw new Error(`TIGERweb: ${res.error.message}`)
    for (const f of res.features ?? []) {
      const a = f.attributes
      out.push({
        geoid: String(a.GEOID),
        pop: Number(a.POP100) || 0,
        hu: Number(a.HU100) || 0,
        aland: Number(a.AREALAND) || 0,
        lat: Number(a.INTPTLAT),
        lon: Number(a.INTPTLON),
      })
    }
    if (!res.exceededTransferLimit && (res.features?.length ?? 0) < page) break
  }
  return out
}

const LAYER_BLOCK_GROUPS = 8

/**
 * 2020 block-group outlines of one county (lon/lat, generalized to about 10 m), for area-weighted allocation and the
 * map's block-group layer.
 */
export async function blockGroupPolygons(c: CountyRef): Promise<GeoJSON.Feature[]> {
  const out: GeoJSON.Feature[] = []
  const page = 1000
  for (let offset = 0; ; offset += page) {
    const url =
      `${TIGER}/${LAYER_BLOCK_GROUPS}/query?where=${encodeURIComponent(`STATE='${c.state}' AND COUNTY='${c.county}'`)}` +
      `&outFields=GEOID,AREALAND&returnGeometry=true&outSR=4326&maxAllowableOffset=0.0001&geometryPrecision=6` +
      `&orderByFields=GEOID&resultOffset=${offset}&resultRecordCount=${page}&f=geojson`
    const res = await getJson<GeoJSON.FeatureCollection & { error?: { message: string } }>(url)
    if (res.error) throw new Error(`TIGERweb: ${res.error.message}`)
    out.push(...(res.features ?? []))
    if ((res.features?.length ?? 0) < page) break
  }
  return out
}
