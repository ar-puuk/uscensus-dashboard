import { unzipSync } from 'fflate'
import { exec, ident, lit, putFile, query } from './db'

/** Extensions GDAL (via DuckDB spatial) can open as the main file of a layer. */
const MAIN_EXT = ['shp', 'gpkg', 'geojson', 'json', 'fgb', 'kml', 'parquet', 'geoparquet', 'gml', 'gdb']
const GDAL_FID = ['OGC_FID', 'fid']
const SIDECAR_EXT = ['shx', 'dbf', 'prj', 'cpg', 'qix', 'sbn', 'sbx']

export interface ZoneField {
  name: string
  type: string
  unique: boolean
  nonNull: boolean
}

export interface ZoneSummary {
  fileName: string
  parts: string[]
  count: number
  crs: { label: string; code: string | null; source: string }
  repaired: number
  empty: number
  nonPolygon: number
  fields: ZoneField[]
  idCandidates: string[]
  bbox: [number, number, number, number]
  ms: number
}

const ext = (n: string) => n.toLowerCase().split('.').pop() ?? ''
const base = (n: string) => n.split(/[\\/]/).pop() ?? n

interface Staged {
  main: string
  parts: string[]
  /** The shapefile's own .prj text, reused as-is when exporting in the source CRS. */
  prj: string | null
}

/** Copy the user's files into DuckDB's virtual file system and find the layer to open. */
async function stage(files: File[]): Promise<Staged> {
  const entries: { name: string; bytes: Uint8Array }[] = []
  for (const f of files) {
    const bytes = new Uint8Array(await f.arrayBuffer())
    if (ext(f.name) === 'zip') {
      const unzipped = unzipSync(bytes)
      for (const [name, data] of Object.entries(unzipped)) {
        if (name.endsWith('/') || name.startsWith('__MACOSX')) continue
        entries.push({ name: base(name), bytes: data })
      }
    } else {
      entries.push({ name: base(f.name), bytes })
    }
  }
  const mains = entries.filter((e) => MAIN_EXT.includes(ext(e.name)))
  if (!mains.length) {
    throw new Error('No zone layer found. Upload a zipped shapefile, GeoPackage, GeoJSON, FlatGeobuf, KML or GeoParquet file.')
  }
  // A shapefile wins when several candidate layers arrive together.
  const main = mains.find((m) => ext(m.name) === 'shp') ?? mains[0]
  if (ext(main.name) === 'shp') {
    const stem = main.name.slice(0, -4).toLowerCase()
    const have = new Set(entries.filter((e) => e.name.toLowerCase().startsWith(stem + '.')).map((e) => ext(e.name)))
    const missing = ['shx', 'dbf'].filter((x) => !have.has(x))
    if (missing.length) throw new Error(`The shapefile is missing its .${missing.join(' and .')} file.`)
  }
  // Read the .prj before staging: handing bytes to the DuckDB worker transfers (empties) their buffer.
  const prjEntry = ext(main.name) === 'shp' ? entries.find((e) => e.name.toLowerCase() === main.name.slice(0, -4).toLowerCase() + '.prj') : undefined
  const prjText = prjEntry ? new TextDecoder().decode(prjEntry.bytes).trim() || null : null
  const dir = `zones_${Date.now()}`
  for (const e of entries) {
    if (MAIN_EXT.includes(ext(e.name)) || SIDECAR_EXT.includes(ext(e.name))) await putFile(`${dir}/${e.name}`, e.bytes)
  }
  return { main: `${dir}/${main.name}`, parts: entries.map((e) => e.name), prj: prjText }
}

export interface CrsInfo {
  label: string
  code: string | null
  /** Text PROJ accepts as the source CRS, or null when none was found. */
  proj: string | null
  /** WKT of the source CRS when the file stated one. */
  wkt?: string | null
}

/** What the export step needs to write files back in the zones' own coordinate system. */
export interface SourceCrs extends CrsInfo {
  prj: string | null
}
let source: SourceCrs | null = null
export const sourceCrs = () => source

async function readCrs(path: string): Promise<CrsInfo> {
  try {
    // Nested Arrow values are awkward in JS, so flatten the first layer's CRS in SQL.
    const [crs] = await query(`SELECT c.name AS name, c.auth_name AS auth, c.auth_code AS code, c.projjson AS projjson, c.wkt AS wkt
      FROM (SELECT layers[1].geometry_fields[1].crs AS c FROM ST_Read_Meta(${lit(path)}))`)
    if (crs && (crs.auth || crs.projjson || crs.wkt)) {
      const id = crs.auth && crs.code ? `${crs.auth}:${crs.code}` : null
      const proj = id ?? ((crs.projjson as string | null) || (crs.wkt as string | null) || null)
      return { label: (crs.name as string | null) || id || 'Custom CRS', code: id, proj, wkt: (crs.wkt as string | null) ?? null }
    }
  } catch {
    // Formats without layer metadata (e.g. GeoParquet) fall through.
  }
  return { label: 'Not stated', code: null, proj: null }
}

/** Read an uploaded zone layer into the `zones` table (geometry in EPSG:4326, original attributes kept). */
export async function importZones(files: File[]): Promise<ZoneSummary> {
  const t0 = performance.now()
  const { main, parts, prj } = await stage(files)
  const isParquet = ['parquet', 'geoparquet'].includes(ext(main))
  const reader = isParquet ? `read_parquet(${lit(main)})` : `ST_Read(${lit(main)})`
  await exec(`CREATE OR REPLACE TABLE zones_raw AS SELECT * FROM ${reader}`)

  const cols = await query(`DESCRIBE zones_raw`)
  const geomCol = (cols.find((c) => String(c.column_type).startsWith('GEOMETRY')) ?? cols.find((c) => c.column_name === 'geom'))
    ?.column_name as string | undefined
  if (!geomCol) throw new Error('The file has no geometry column.')

  let crs = isParquet ? { label: 'Not stated', code: null, proj: null } as CrsInfo : await readCrs(main)
  if (!crs.proj) {
    // Assume longitude/latitude when coordinates fit, as GeoJSON and most GeoParquet files are.
    const [b] = await query(`SELECT max(abs(ST_XMax(${ident(geomCol)}))) AS x, max(abs(ST_YMax(${ident(geomCol)}))) AS y FROM zones_raw`)
    if (Number(b.x) <= 180 && Number(b.y) <= 90) crs = { label: 'WGS 84 (assumed)', code: 'EPSG:4326', proj: 'EPSG:4326' }
    else throw new Error('The layer does not say which coordinate system it uses. Include the .prj file, or save it with a CRS.')
  }

  const g = ident(geomCol)
  const to4326 =
    crs.code === 'EPSG:4326'
      ? `ST_MakeValid(${g})`
      : `ST_Transform(ST_MakeValid(${g}), ${lit(crs.proj!)}, 'EPSG:4326', always_xy := true)`
  const keep = cols
    .filter((c) => c.column_name !== geomCol && !GDAL_FID.includes(String(c.column_name)))
    .map((c) => ident(String(c.column_name)))
  await exec(`CREATE OR REPLACE TABLE zones AS
    SELECT row_number() OVER () AS _zid, ${keep.length ? keep.join(', ') + ',' : ''}
      NOT ST_IsValid(${g}) AS _repaired,
      ${to4326} AS geom,
      ST_Force2D(ST_MakeValid(${g})) AS geom_src
    FROM zones_raw`)
  source = { ...crs, prj }

  const [s] = await query(`SELECT count(*) AS n, count(*) FILTER (WHERE _repaired) AS repaired,
      count(*) FILTER (WHERE geom IS NULL OR ST_IsEmpty(geom)) AS empty,
      count(*) FILTER (WHERE ST_GeometryType(geom) NOT IN ('POLYGON', 'MULTIPOLYGON')) AS nonpoly,
      min(ST_XMin(geom)) AS x0, min(ST_YMin(geom)) AS y0, max(ST_XMax(geom)) AS x1, max(ST_YMax(geom)) AS y1
    FROM zones`)

  const fields: ZoneField[] = []
  // GDAL adds its own feature id (OGC_FID / fid); it is not the user's data.
  const attrCols = cols.filter((c) => c.column_name !== geomCol && !GDAL_FID.includes(String(c.column_name)))
  if (attrCols.length) {
    const stats = attrCols
      .map((c) => {
        const q = ident(String(c.column_name))
        return `count(DISTINCT ${q}) AS ${ident('d_' + c.column_name)}, count(${q}) AS ${ident('n_' + c.column_name)}`
      })
      .join(', ')
    const [st] = await query(`SELECT ${stats} FROM zones`)
    for (const c of attrCols) {
      const name = String(c.column_name)
      const n = Number(st['n_' + name])
      fields.push({
        name,
        type: String(c.column_type),
        unique: Number(st['d_' + name]) === Number(s.n),
        nonNull: n === Number(s.n),
      })
    }
  }
  const idLike = /(^|_)(taz|maz|zone|id|zid|no|num)(_|$|id)/i
  const idCandidates = fields
    .filter((f) => f.unique && f.nonNull && /INT|VARCHAR|BIGINT|DOUBLE/.test(f.type))
    .sort((a, b) => Number(idLike.test(b.name)) - Number(idLike.test(a.name)) || Number(/INT/.test(b.type)) - Number(/INT/.test(a.type)))
    .map((f) => f.name)

  return {
    fileName: files.length === 1 ? files[0].name : base(main),
    parts,
    count: Number(s.n),
    crs: { label: crs.label, code: crs.code, source: crs.proj ?? '' },
    repaired: Number(s.repaired),
    empty: Number(s.empty),
    nonPolygon: Number(s.nonpoly),
    fields,
    idCandidates,
    bbox: [Number(s.x0), Number(s.y0), Number(s.x1), Number(s.y1)],
    ms: Math.round(performance.now() - t0),
  }
}

/** Zones as a GeoJSON FeatureCollection in EPSG:4326, with the chosen id as `id` and in properties. */
export async function zonesGeoJson(idField: string, extra: string[] = []): Promise<GeoJSON.FeatureCollection> {
  const extras = extra.map((e) => `, ${ident(e)}`).join('')
  const rows = await query(`SELECT _zid, ${ident(idField)} AS zone_id${extras}, ST_AsGeoJSON(geom) AS gj FROM zones`)
  return {
    type: 'FeatureCollection',
    features: rows.map((r) => {
      const { gj, ...props } = r
      return { type: 'Feature', id: Number(r._zid), properties: props, geometry: JSON.parse(String(gj)) }
    }),
  }
}
