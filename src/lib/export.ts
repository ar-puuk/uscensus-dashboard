import { checksMarkdown, type CheckReport } from './checks'
import { zipSync, strToU8 } from 'fflate'
import sqlWasmUrl from 'sql.js/dist/sql-wasm-browser.wasm?url'
import { dropFile, exec, getFile, ident, lit, query } from './db'
import type { RunResult } from './pipeline'
import { sourceCrs } from './zones'
import type { VariableDef } from './types'
import {
  csvCell,
  geojsonGeometry,
  gpkgGeometry,
  parseWkb,
  shortNames,
  writeKml,
  writeShapefile,
  xlsxParts,
  type Field,
  type Polygon,
  type Value,
} from './writers'

/*
 * Why most formats are written here rather than by GDAL: in DuckDB-WASM 1.33 (DuckDB 2.0.1) GDAL's COPY reports
 * success but writes damaged files for every driver that seeks back to patch a header (Shapefile, FlatGeobuf,
 * GeoPackage, and even GeoJSON gets a stray first byte). DuckDB's own Parquet and CSV writers are fine.
 * See docs/DECISIONS.md.
 */

export type ExportFormat = 'gpkg' | 'shp' | 'fgb' | 'geojson' | 'parquet' | 'csv' | 'xlsx' | 'kml'

export interface FormatInfo {
  id: ExportFormat
  label: string
  ext: string
  /** 'any': source CRS or WGS 84; 'wgs84': the format requires lon/lat; 'none': no geometry. */
  crs: 'any' | 'wgs84' | 'none'
  blurb: string
}

export const FORMATS: FormatInfo[] = [
  { id: 'gpkg', label: 'GeoPackage', ext: 'gpkg', crs: 'any', blurb: 'One file, full field names. Opens in QGIS, ArcGIS Pro, TransCAD.' },
  { id: 'shp', label: 'Shapefile', ext: 'zip', crs: 'any', blurb: 'Zipped .shp/.shx/.dbf/.prj/.cpg. Field names cut to 10 characters.' },
  { id: 'parquet', label: 'GeoParquet', ext: 'parquet', crs: 'any', blurb: 'Compact and typed. For DuckDB, Python, R and modern GIS.' },
  { id: 'fgb', label: 'FlatGeobuf', ext: 'fgb', crs: 'any', blurb: 'Fast streaming format for web maps and QGIS.' },
  { id: 'geojson', label: 'GeoJSON', ext: 'geojson', crs: 'wgs84', blurb: 'Plain text, always longitude/latitude (RFC 7946).' },
  { id: 'kml', label: 'KML', ext: 'kml', crs: 'wgs84', blurb: 'For Google Earth. Always longitude/latitude.' },
  { id: 'csv', label: 'CSV', ext: 'csv', crs: 'none', blurb: 'Attributes only, no geometry. For spreadsheets and models.' },
  { id: 'xlsx', label: 'Excel', ext: 'xlsx', crs: 'none', blurb: 'Attributes plus a data-dictionary sheet. No geometry.' },
]

export interface ExportContext {
  defs: VariableDef[]
  run: RunResult
  year: number
  idField: string
  keepFields: string[]
  zoneFile: string
  /** MAZ → TAZ: also write totals by this field. */
  parentField?: string
  /** Reasonableness checks shown on the Review step, written into methods.md. */
  checks?: CheckReport
  /** Queries the user saved on the Review step, with how many zones each returns. */
  selections?: { name: string; sql: string; count: number }[]
}

export interface ExportOptions {
  format: ExportFormat
  crs: 'source' | 'wgs84'
  baseName: string
  /** Decimal places for estimated (non-integer) values. */
  decimals: number
  /** Add data_dictionary.csv, methods.md and recipe.json (the download becomes a .zip). */
  docs: boolean
}

export interface ExportedField {
  /** Name in the written file (shortened for Shapefile). */
  name: string
  /** Full column name. */
  full: string
  type: Field['type']
  label: string
  source: string
  formula: string
  method: string
}

export interface ExportOutput {
  blob: Blob
  fileName: string
  fields: ExportedField[]
  crsLabel: string
  notes: string[]
  /** Every file written, with its size before zipping. */
  files: { name: string; bytes: number }[]
  ms: number
}

const WGS84_WKT =
  'GEOGCS["WGS 84",DATUM["WGS_1984",SPHEROID["WGS 84",6378137,298.257223563,AUTHORITY["EPSG","7030"]],AUTHORITY["EPSG","6326"]],PRIMEM["Greenwich",0,AUTHORITY["EPSG","8901"]],UNIT["degree",0.0174532925199433,AUTHORITY["EPSG","9122"]],AXIS["Latitude",NORTH],AXIS["Longitude",EAST],AUTHORITY["EPSG","4326"]]'
const WGS84_ESRI =
  'GEOGCS["GCS_WGS_1984",DATUM["D_WGS_1984",SPHEROID["WGS_1984",6378137.0,298.257223563]],PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]]'

const q = ident
const safeBase = (s: string) => s.trim().replace(/\.[a-z0-9]+$/i, '').replace(/[^\w.-]+/g, '_').replace(/^_+|_+$/g, '') || 'zones_se'

// ---------------------------------------------------------------- Metadata

function datasetLabel(d: VariableDef, run: RunResult): string {
  switch (d.dataset) {
    case 'acs5':
      return run.vintages.acs ? `ACS 5-year ${run.vintages.acs - 4}–${run.vintages.acs}` : 'ACS 5-year'
    case 'dec':
      return `${run.census} Census ${run.census >= 2020 ? 'DHC' : 'SF1'}`
    case 'tiger':
      return `${run.census} Census (TIGERweb block counts)`
    case 'nces':
      if (d.table.includes('PRIVATE')) return `NCES private schools ${run.vintages.private ?? ''}`.trim()
      if (d.table.includes('POSTSECONDARY')) return `NCES postsecondary institutions ${run.vintages.college ?? ''}`.trim()
      return `NCES public schools ${run.vintages.nces ?? ''}`.trim()
  }
}

function methodLabel(d: VariableDef, run: RunResult): string {
  switch (d.dataset) {
    case 'acs5':
      return run.allocation === 'area'
        ? 'Block-group estimate split by the share of the block group’s area inside the zone'
        : `Block-group estimate split to ${run.census} blocks by ${run.census} ${d.weight}, summed by block internal point`
    case 'dec':
    case 'tiger':
      return run.vintages.pep
        ? `${run.census} block counts summed by block internal point, scaled by county growth (Population Estimates ${run.vintages.pep})`
        : `Exact ${run.census} block counts, summed by block internal point`
    case 'nces':
      return 'Sum over school locations inside the zone'
  }
}

function describeFields(ctx: ExportContext, names: string[], types: Map<string, Field['type']>, short: string[] | null): ExportedField[] {
  const byCol = new Map<string, { d: VariableDef; label: string; formula: string }>()
  for (const d of ctx.defs)
    for (const c of d.columns)
      byCol.set(c.name, {
        d,
        label: c.label,
        formula: c.terms.map((t, i) => `${t.sign === -1 ? '− ' : i ? '+ ' : ''}${t.v}`).join(' '),
      })
  const extra = new Map((ctx.run.extras ?? []).map((e) => [e.name, e]))
  return names.map((n, i) => {
    const hit = byCol.get(n)
    const base = { name: short ? short[i] : n, full: n, type: types.get(n) ?? 'real' }
    const ex = extra.get(n)
    if (ex) {
      const of = byCol.get(ex.of)
      return {
        ...base,
        label: ex.label,
        source: of ? `${datasetLabel(of.d, ctx.run)}, ${of.d.table}` : '',
        formula: ex.kind === 'share' ? `${ex.of} / table total (line _001)` : ex.kind === 'derived' ? (ex.formula ?? '') : `MOE of ${ex.of}`,
        method:
          ex.kind === 'share'
            ? 'Zone sum of the column divided by the zone sum of the table total'
            : ex.kind === 'derived'
              ? 'Computed per zone from the summed columns'
              : 'Root of the summed squares of each block group’s MOE times the zone’s share of it (an approximation)',
      }
    }
    if (n === ctx.idField) return { ...base, label: 'Zone id', source: ctx.zoneFile, formula: '', method: 'From the uploaded zones' }
    if (!hit) return { ...base, label: n, source: ctx.zoneFile, formula: '', method: 'From the uploaded zones' }
    return {
      ...base,
      label: hit.d.label === hit.label ? hit.label : `${hit.d.label}: ${hit.label}`,
      source: `${datasetLabel(hit.d, ctx.run)}${hit.d.table && hit.d.dataset !== 'tiger' ? `, ${hit.d.table}` : ''}`,
      formula: hit.formula,
      method: methodLabel(hit.d, ctx.run) + (ctx.run.integerized ? '; bucket-rounded to whole numbers' : ''),
    }
  })
}

function dictionaryCsv(fields: ExportedField[]): string {
  const head = ['field', 'full_name', 'type', 'label', 'source', 'formula', 'method']
  const rows = fields.map((f) => [f.name, f.full, f.type, f.label, f.source, f.formula, f.method])
  return [head, ...rows].map((r) => r.map(csvCell).join(',')).join('\r\n') + '\r\n'
}

function methodsMd(ctx: ExportContext, fields: ExportedField[], crsLabel: string, fmt: FormatInfo): string {
  const r = ctx.run
  const pct = (a: number, b: number) => (b ? `${((100 * a) / b).toFixed(1)}%` : '–')
  const lines = [
    `# Zone socioeconomic data: methods`,
    '',
    `Created ${new Date().toISOString().slice(0, 10)} for **${ctx.zoneFile}** (${ctx.year} data year), written as ${fmt.label} in ${crsLabel}.`,
    '',
    '## Sources',
    '',
    ...(r.vintages.dec ? [r.census >= 2020 ? `- 2020 Census Demographic and Housing Characteristics (DHC), block level, Census API.` : `- ${r.census} Census Summary File 1 (SF1), block level, Census API.`] : []),
    ...(r.vintages.acs ? [`- American Community Survey 5-year estimates ${r.vintages.acs - 4}–${r.vintages.acs}, block-group level, Census API.`] : []),
    ...(ctx.defs.some((d) => d.dataset === 'tiger') ? [`- ${r.census} Census block population and housing-unit counts (TIGERweb).`] : []),
    ...(r.vintages.nces ? [`- NCES EDGE public school locations and enrollment, school year ${r.vintages.nces}.`] : []),
    ...(r.vintages.private ? [`- NCES Private School Survey locations, school year ${r.vintages.private} (counts of schools).`] : []),
    ...(r.vintages.college ? [`- NCES IPEDS postsecondary institution locations, ${r.vintages.college} (counts of institutions).`] : []),
    ...(r.vintages.pep ? [`- Census Bureau Population Estimates, county totals (${r.vintages.pep}), to bring ${r.census} counts to ${ctx.year}.`] : []),
    `- ${r.census} Census block internal points (TIGERweb) for ${r.counties.map((c) => c.name).join(', ')}.`,
    ...(r.vintages.acs && Math.floor(r.vintages.acs / 10) * 10 !== r.census ? [`- ${Math.floor(r.vintages.acs / 10) * 10} block-group outlines (TIGERweb), to place ${r.census} blocks in the ACS block groups.`] : []),
    '',
    '## How values reach zones',
    '',
    `1. Every ${r.census} census block in the counties above is placed in the zone that contains its internal point.`,
    '2. Decennial and TIGERweb block counts are summed as they are; they are exact.',
    ...(r.allocation === 'area'
      ? [
          '3. ACS block-group estimates are split by the share of each block group’s area that falls inside the zone.',
          '   This assumes people and households are spread evenly over the block group, including parks and water.',
        ]
      : [
          '3. ACS block-group estimates are split to their blocks in proportion to each block’s share of the group’s',
          `   weight (${r.census} households unless the variable says otherwise), then summed to zones. Splitting assumes the`,
          '   characteristic is spread like the weight within a block group; small zones inherit ACS margins of error.',
          ...(r.vintages.acs && Math.floor(r.vintages.acs / 10) * 10 !== r.census
            ? [`   ACS ${r.vintages.acs} is published for ${Math.floor(r.vintages.acs / 10) * 10} block groups, so each ${r.census} block was first placed in the block group that holds its internal point.`]
            : []),
        ]),
    '4. Schools and colleges are counted in the zone that contains their location.',
    ...(r.vintages.pep ? [`5. ${r.census} counts are multiplied by their county’s population growth from April ${r.census} to ${r.vintages.pep}.`] : []),
    ...(r.extras?.some((e) => e.kind === 'moe')
      ? ['', 'Margins of error (90%) for ACS columns are approximated as the root of the summed squares of each block group’s MOE times the zone’s share of that block group (ACS handbook, formula 1). They ignore covariance, so treat them as indicative.']
      : []),
    ...(r.extras?.some((e) => e.kind === 'share') ? ['', 'Share columns (_SH) divide the zone’s sum of a column by the zone’s sum of the table total.'] : []),
    ...(r.integerized ? ['', 'Count columns were bucket-rounded to whole numbers: each zone is rounded down, then the zones with the largest remainders get one more until the regional total is matched.'] : []),
    '',
    '## Checks',
    '',
    `- Blocks: ${r.blocks.toLocaleString()} read, ${r.blocksInZones.toLocaleString()} inside zones.`,
    ...(r.zonesWithoutBlocks ? [`- ${r.zonesWithoutBlocks} zones contain no block internal point and get zeros for block-based values.`] : []),
    ...r.columns.map((c) => `- ${c.name}: ${Math.round(c.zones).toLocaleString()} in zones of ${Math.round(c.region).toLocaleString()} in the counties read (${pct(c.zones, c.region)}).${c.unallocated ? ` ${Math.round(c.unallocated).toLocaleString()} could not be split (block groups with zero weight).` : ''}`),
    ...r.parts.map((p) => `- ${p.label}: parts add up to the table total in ${p.zonesOk} of ${p.zones} zones.`),
    ...r.notes.map((n) => `- ${n}`),
    ...(ctx.checks ? checksMarkdown(ctx.checks, ctx.selections) : []),
    '',
    '## Fields',
    '',
    '| Field | Label | Source | Formula |',
    '|---|---|---|---|',
    ...fields.map((f) => `| ${f.name}${f.name !== f.full ? ` (${f.full})` : ''} | ${f.label} | ${f.source} | ${f.formula.replaceAll('|', '\\|')} |`),
    '',
    'Census data: U.S. Census Bureau. This product uses the Census Bureau Data API but is not endorsed or certified by the Census Bureau.',
    '',
  ]
  return lines.join('\n')
}

// ---------------------------------------------------------------- Data

interface Table {
  names: string[]
  types: Map<string, Field['type']>
  rows: Value[][]
  geoms: (Polygon[] | null)[]
}

async function columnTypes(names: string[]): Promise<Map<string, Field['type']>> {
  const desc = await query(`DESCRIBE SELECT * EXCLUDE (geom, _zid) FROM result`)
  const types = new Map<string, Field['type']>()
  const reals: string[] = []
  for (const d of desc) {
    const n = String(d.column_name)
    const t = String(d.column_type)
    if (/INT/.test(t)) types.set(n, 'int')
    else if (/DOUBLE|FLOAT|DECIMAL|REAL/.test(t)) {
      types.set(n, 'real')
      reals.push(n)
    } else types.set(n, 'text')
  }
  // Counts stored as DOUBLE (block sums, school enrollment) are written as integers when every value is whole.
  if (reals.length) {
    const [r] = await query(`SELECT ${reals.map((n, i) => `coalesce(bool_and(${q(n)} = round(${q(n)})), true) AS c${i}`).join(', ')} FROM result`)
    reals.forEach((n, i) => r[`c${i}`] && types.set(n, 'int'))
  }
  return new Map(names.map((n) => [n, types.get(n) ?? 'text']))
}

async function readTable(geom: 'source' | 'wgs84' | 'none', decimals: number): Promise<Table> {
  const desc = await query(`DESCRIBE SELECT * EXCLUDE (geom, _zid) FROM result`)
  const names = desc.map((d) => String(d.column_name))
  const types = await columnTypes(names)
  const geomSql = geom === 'none' ? '' : `, ST_AsWKB(ST_Force2D(${geom === 'source' ? 'z.geom_src' : 'r.geom'})) AS __wkb`
  const res = await query(`SELECT ${names.map((n) => `r.${q(n)}`).join(', ')}${geomSql}
    FROM result r JOIN zones z ON z._zid = r._zid ORDER BY r._zid`)
  const f = 10 ** decimals
  const rows: Value[][] = []
  const geoms: (Polygon[] | null)[] = []
  for (const r of res) {
    rows.push(
      names.map((n) => {
        const v = r[n]
        if (v == null) return null
        const t = types.get(n)
        if (t === 'text') return String(v)
        const x = Number(v)
        return t === 'int' ? Math.round(x) : Math.round(x * f) / f
      }),
    )
    if (geom !== 'none') geoms.push(r.__wkb ? parseWkb(r.__wkb as Uint8Array) : null)
  }
  return { names, types, rows, geoms }
}

/** ESRI-flavoured WKT for a .prj, made by GDAL (writing a one-line text file is unaffected by the seek problem). */
async function esriPrj(srs: string): Promise<string | null> {
  const stem = `prj_${Date.now()}`
  try {
    await exec('SET geometry_always_xy = true')
    await exec(`COPY (SELECT ST_Point(0, 0) AS geom) TO '${stem}.shp' (FORMAT GDAL, DRIVER 'ESRI Shapefile', SRS ${lit(srs)})`)
    const text = new TextDecoder().decode(await getFile(`${stem}.prj`)).trim()
    return text.startsWith('PROJCS') || text.startsWith('GEOGCS') || text.startsWith('COMPD') ? text : null
  } catch {
    return null
  } finally {
    for (const x of ['shp', 'shx', 'dbf', 'prj', 'cpg']) await dropFile(`${stem}.${x}`)
  }
}

interface OutCrs {
  label: string
  /** EPSG code when there is one. */
  epsg: number | null
  /** Text for ST_SetCRS / PROJ. */
  proj: string
  wkt: string | null
}

function outCrs(choice: 'source' | 'wgs84'): OutCrs {
  const src = sourceCrs()
  if (choice === 'wgs84' || !src || !src.proj || src.code === 'EPSG:4326') {
    return { label: 'WGS 84 (EPSG:4326)', epsg: 4326, proj: 'EPSG:4326', wkt: WGS84_WKT }
  }
  const m = src.code?.match(/^EPSG:(\d+)$/i)
  return {
    label: src.code && src.label !== src.code ? `${src.label} (${src.code})` : src.label,
    epsg: m ? Number(m[1]) : null,
    proj: src.proj,
    wkt: src.wkt ?? null,
  }
}

// ---------------------------------------------------------------- Writers that need the engine

async function writeNative(kind: 'parquet' | 'csv', names: string[], types: Map<string, Field['type']>, decimals: number, crs: OutCrs | null): Promise<{ bytes: Uint8Array; notes: string[] }> {
  const notes: string[] = []
  const file = `export_${Date.now()}.${kind}`
  const cols = names
    .map((n) => {
      const t = types.get(n)
      if (t === 'int') return `round(r.${q(n)})::BIGINT AS ${q(n)}`
      if (t === 'real') return `round(r.${q(n)}, ${decimals}) AS ${q(n)}`
      return `r.${q(n)}`
    })
    .join(', ')
  const from = `FROM result r JOIN zones z ON z._zid = r._zid ORDER BY r._zid`
  try {
    if (kind === 'csv') {
      await exec(`COPY (SELECT ${cols} ${from}) TO '${file}' (FORMAT CSV, HEADER)`)
    } else {
      const g = crs!.epsg === 4326 ? 'ST_Force2D(r.geom)' : 'ST_Force2D(z.geom_src)'
      try {
        await exec(`COPY (SELECT ${cols}, ST_SetCRS(${g}, ${lit(crs!.epsg ? `EPSG:${crs!.epsg}` : crs!.proj)}) AS geometry ${from}) TO '${file}' (FORMAT PARQUET, COMPRESSION ZSTD)`)
      } catch {
        // A CRS DuckDB cannot name is left out of the metadata rather than failing the export.
        await exec(`COPY (SELECT ${cols}, ${g} AS geometry ${from}) TO '${file}' (FORMAT PARQUET, COMPRESSION ZSTD)`)
        notes.push('The coordinate system could not be recorded in the GeoParquet metadata; it is described in methods.md.')
      }
    }
    return { bytes: await getFile(file), notes }
  } finally {
    await dropFile(file)
  }
}

async function writeGpkg(layer: string, t: Table, crs: OutCrs, fields: Field[]): Promise<Uint8Array> {
  const initSqlJs = (await import('sql.js')).default
  const SQL = await initSqlJs({ locateFile: () => sqlWasmUrl })
  const db = new SQL.Database()
  try {
    const srsId = crs.epsg ?? 100000
    db.run(`PRAGMA application_id = 1196444487; PRAGMA user_version = 10400;
      CREATE TABLE gpkg_spatial_ref_sys (srs_name TEXT NOT NULL, srs_id INTEGER PRIMARY KEY, organization TEXT NOT NULL,
        organization_coordsys_id INTEGER NOT NULL, definition TEXT NOT NULL, description TEXT);
      CREATE TABLE gpkg_contents (table_name TEXT NOT NULL PRIMARY KEY, data_type TEXT NOT NULL, identifier TEXT UNIQUE,
        description TEXT DEFAULT '', last_change DATETIME NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ','now')),
        min_x DOUBLE, min_y DOUBLE, max_x DOUBLE, max_y DOUBLE, srs_id INTEGER,
        CONSTRAINT fk_gc_r_srs_id FOREIGN KEY (srs_id) REFERENCES gpkg_spatial_ref_sys(srs_id));
      CREATE TABLE gpkg_geometry_columns (table_name TEXT NOT NULL, column_name TEXT NOT NULL, geometry_type_name TEXT NOT NULL,
        srs_id INTEGER NOT NULL, z TINYINT NOT NULL, m TINYINT NOT NULL,
        CONSTRAINT pk_geom_cols PRIMARY KEY (table_name, column_name),
        CONSTRAINT uk_gc_table_name UNIQUE (table_name),
        CONSTRAINT fk_gc_tn FOREIGN KEY (table_name) REFERENCES gpkg_contents(table_name),
        CONSTRAINT fk_gc_srs FOREIGN KEY (srs_id) REFERENCES gpkg_spatial_ref_sys (srs_id));`)
    const srs = db.prepare('INSERT INTO gpkg_spatial_ref_sys VALUES (?, ?, ?, ?, ?, ?)')
    srs.run(['Undefined cartesian SRS', -1, 'NONE', -1, 'undefined', 'undefined cartesian coordinate reference system'])
    srs.run(['Undefined geographic SRS', 0, 'NONE', 0, 'undefined', 'undefined geographic coordinate reference system'])
    srs.run(['WGS 84 geodetic', 4326, 'EPSG', 4326, WGS84_WKT, 'longitude/latitude coordinates in decimal degrees on the WGS 84 spheroid'])
    if (srsId !== 4326) srs.run([crs.label, srsId, crs.epsg ? 'EPSG' : 'NONE', srsId, crs.wkt ?? 'undefined', null])
    srs.free()

    const sqlType = (f: Field) => (f.type === 'int' ? 'INTEGER' : f.type === 'real' ? 'REAL' : 'TEXT')
    db.run(`CREATE TABLE ${q(layer)} (fid INTEGER PRIMARY KEY AUTOINCREMENT NOT NULL, geom MULTIPOLYGON${fields.map((f) => `, ${q(f.name)} ${sqlType(f)}`).join('')})`)
    let env: number[] | null = null
    const ins = db.prepare(`INSERT INTO ${q(layer)} (geom${fields.map((f) => `, ${q(f.name)}`).join('')}) VALUES (?${', ?'.repeat(fields.length)})`)
    db.run('BEGIN')
    t.rows.forEach((row, i) => {
      const g = t.geoms[i]
      if (g)
        for (const p of g)
          for (const [x, y] of p[0] ?? []) {
            env = env ? [Math.min(env[0], x), Math.min(env[1], y), Math.max(env[2], x), Math.max(env[3], y)] : [x, y, x, y]
          }
      ins.run([gpkgGeometry(g, srsId), ...row])
    })
    db.run('COMMIT')
    ins.free()
    const e = (env as number[] | null) ?? [null, null, null, null]
    db.run('INSERT INTO gpkg_contents (table_name, data_type, identifier, description, min_x, min_y, max_x, max_y, srs_id) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)', [
      layer, 'features', layer, 'Zone socioeconomic data', e[0], e[1], e[2], e[3], srsId,
    ])
    db.run('INSERT INTO gpkg_geometry_columns VALUES (?, ?, ?, ?, 0, 0)', [layer, 'geom', 'MULTIPOLYGON', srsId])
    return db.export()
  } finally {
    db.close()
  }
}

async function writeFgb(t: Table, crs: OutCrs, fields: Field[]): Promise<Uint8Array> {
  const { serialize } = await import('flatgeobuf/geojson')
  const fc: GeoJSON.FeatureCollection = {
    type: 'FeatureCollection',
    features: t.rows.map((row, i) => ({
      type: 'Feature',
      // FlatGeobuf takes its schema from the first feature, so every property is present on every feature.
      properties: Object.fromEntries(fields.map((f, j) => [f.name, row[j] ?? (f.type === 'text' ? '' : 0)])),
      geometry: geojsonGeometry(t.geoms[i], 9) ?? { type: 'MultiPolygon', coordinates: [] },
    })),
  }
  return serialize(fc, crs.epsg ?? 0)
}

// ---------------------------------------------------------------- Entry point

interface FormatFiles {
  files: Record<string, Uint8Array>
  fields: ExportedField[]
  crsLabel: string
  notes: string[]
}

/** Write one format. Shapefile yields its five parts; every other format yields one file. */
async function formatFiles(ctx: ExportContext, format: ExportFormat, crsChoice: 'source' | 'wgs84', base: string, decimals: number): Promise<FormatFiles> {
  const fmt = FORMATS.find((f) => f.id === format)!
  const notes: string[] = []
  const crs = fmt.crs === 'none' ? null : outCrs(fmt.crs === 'wgs84' ? 'wgs84' : crsChoice)
  const geomMode = !crs ? 'none' : crs.epsg === 4326 ? 'wgs84' : 'source'
  let main: Uint8Array | string
  let extra: Record<string, Uint8Array> = {}
  let fileNames: string[] | null = null
  let types: Map<string, Field['type']>
  let names: string[]

  if (fmt.id === 'xlsx') {
    const t = await readTable('none', decimals)
    names = t.names
    types = t.types
    const fields: Field[] = names.map((n) => ({ name: n, type: types.get(n)!, decimals }))
    const described = describeFields(ctx, names, types, null)
    const dict: Field[] = ['field', 'type', 'label', 'source', 'formula', 'method'].map((n) => ({ name: n, type: 'text' }))
    const parts = xlsxParts(
      [
        { name: 'zones', fields, rows: t.rows },
        { name: 'dictionary', fields: dict, rows: described.map((f) => [f.full, f.type, f.label, f.source, f.formula, f.method]) },
      ],
      strToU8,
    )
    main = zipSync(parts, { level: 6 })
  } else if (fmt.id === 'parquet' || fmt.id === 'csv') {
    const desc = await query(`DESCRIBE SELECT * EXCLUDE (geom, _zid) FROM result`)
    names = desc.map((d) => String(d.column_name))
    types = await columnTypes(names)
    const out = await writeNative(fmt.id, names, types, decimals, crs)
    main = out.bytes
    notes.push(...out.notes)
  } else {
    const t = await readTable(geomMode, decimals)
    names = t.names
    types = t.types
    if (fmt.id === 'shp') fileNames = shortNames(names)
    const fields: Field[] = names.map((n, i) => ({ name: fileNames ? fileNames[i] : n, type: types.get(n)!, decimals }))
    const idIndex = Math.max(0, names.indexOf(ctx.idField))
    switch (fmt.id) {
      case 'shp': {
        const { shp, shx, dbf } = writeShapefile(t.geoms, fields, t.rows)
        const src = sourceCrs()
        const prj = crs!.epsg === 4326 ? WGS84_ESRI : src?.prj || (await esriPrj(crs!.epsg ? `EPSG:${crs!.epsg}` : crs!.proj))
        if (!prj) notes.push('No .prj could be made for this coordinate system; set it by hand when you open the file.')
        main = shp
        extra = { [`${base}.shx`]: shx, [`${base}.dbf`]: dbf, [`${base}.cpg`]: strToU8('UTF-8'), ...(prj ? { [`${base}.prj`]: strToU8(prj) } : {}) }
        break
      }
      case 'gpkg':
        main = await writeGpkg(base, t, crs!, fields)
        break
      case 'fgb':
        if (!crs!.epsg) notes.push('FlatGeobuf stores EPSG codes only, so this file does not name its coordinate system.')
        main = await writeFgb(t, crs!, fields)
        break
      case 'geojson': {
        const features = t.rows.map((row, i) => ({
          type: 'Feature' as const,
          properties: Object.fromEntries(fields.map((f, j) => [f.name, row[j]])),
          geometry: geojsonGeometry(t.geoms[i]),
        }))
        main = JSON.stringify({ type: 'FeatureCollection', name: base, features })
        break
      }
      case 'kml':
        main = writeKml(base, t.geoms, fields, t.rows, idIndex)
        break
    }
  }
  const mainName = `${base}.${fmt.id === 'shp' ? 'shp' : fmt.ext}`
  return {
    files: { [mainName]: typeof main! === 'string' ? strToU8(main!) : main!, ...extra },
    fields: describeFields(ctx, names, types, fileNames),
    crsLabel: crs?.label ?? 'no geometry',
    notes,
  }
}

const MIME: Record<string, string> = {
  gpkg: 'application/geopackage+sqlite3',
  parquet: 'application/vnd.apache.parquet',
  fgb: 'application/octet-stream',
  geojson: 'application/geo+json',
  kml: 'application/vnd.google-earth.kml+xml',
  csv: 'text/csv',
  xlsx: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
}

export interface BundleOptions {
  formats: ExportFormat[]
  crs: 'source' | 'wgs84'
  baseName: string
  decimals: number
  /** Add data_dictionary.csv, methods.md and recipe.json. */
  docs: boolean
  /** Extra settings stored in recipe.json so the run can be repeated. */
  recipeExtra?: Record<string, unknown>
}

export function recipeJson(ctx: ExportContext, extra: Record<string, unknown> = {}): string {
  return JSON.stringify(
    {
      app: 'zone-data-studio',
      version: 1,
      created: new Date().toISOString(),
      year: ctx.year,
      zones: { file: ctx.zoneFile, idField: ctx.idField, keepFields: ctx.keepFields },
      vintages: ctx.run.vintages,
      counties: ctx.run.counties.map(({ state, county, name }) => ({ state, county, name })),
      ...extra,
      variables: ctx.defs,
    },
    null,
    2,
  )
}

/**
 * Write one or more formats. A single non-shapefile format without docs downloads as that file;
 * anything else comes as one zip.
 */
export async function exportBundle(ctx: ExportContext, opts: BundleOptions): Promise<ExportOutput> {
  const t0 = performance.now()
  if (!opts.formats.length) throw new Error('Choose at least one format.')
  const base = safeBase(opts.baseName)
  const files: Record<string, Uint8Array> = {}
  const notes: string[] = []
  let fields: ExportedField[] = []
  let crsLabel = 'no geometry'
  for (const f of opts.formats) {
    const out = await formatFiles(ctx, f, opts.crs, base, opts.decimals)
    Object.assign(files, out.files)
    for (const n of out.notes) if (!notes.includes(n)) notes.push(n)
    // The dictionary lists shapefile names when there is a shapefile (they are the ones that differ).
    if (!fields.length || f === 'shp') fields = out.fields
    if (out.crsLabel !== 'no geometry' && (crsLabel === 'no geometry' || FORMATS.find((x) => x.id === f)!.crs === 'any')) crsLabel = out.crsLabel
  }
  if (ctx.parentField) {
    const roll = await parentRollup(ctx, opts.decimals)
    if (roll) files[`${base}_by_${safeBase(ctx.parentField)}.csv`] = roll
  }
  const only = opts.formats.length === 1 ? FORMATS.find((x) => x.id === opts.formats[0])! : null
  const sizes = () => Object.entries(files).map(([name, b]) => ({ name, bytes: b.byteLength }))
  if (only && only.id !== 'shp' && !opts.docs && !ctx.parentField) {
    const [name, bytes] = Object.entries(files)[0]
    return { blob: new Blob([bytes as BlobPart], { type: MIME[only.id] }), fileName: name, fields, crsLabel, notes, files: sizes(), ms: Math.round(performance.now() - t0) }
  }
  if (opts.docs) {
    const fmtLabel = { ...FORMATS[0], label: opts.formats.map((f) => FORMATS.find((x) => x.id === f)!.label).join(', ') }
    files['data_dictionary.csv'] = strToU8(dictionaryCsv(fields))
    files['methods.md'] = strToU8(methodsMd(ctx, fields, crsLabel, fmtLabel))
    files['recipe.json'] = strToU8(recipeJson(ctx, { output: { formats: opts.formats, crs: crsLabel, decimals: opts.decimals }, ...opts.recipeExtra }))
  }
  const blob = new Blob([zipSync(files, { level: 6 }) as BlobPart], { type: 'application/zip' })
  const fileName = only ? `${base}${only.id === 'shp' ? '_shp' : `_${only.ext}`}.zip` : `${base}.zip`
  return { blob, fileName, fields, crsLabel, notes, files: sizes(), ms: Math.round(performance.now() - t0) }
}

/**
 * Totals by the parent zone field (MAZ → TAZ). Counts are summed; shares are recomputed from the summed counts
 * and table totals cannot be, so they are left out, and margins of error are combined as root-sum-of-squares.
 */
async function parentRollup(ctx: ExportContext, decimals: number): Promise<Uint8Array | null> {
  const p = ctx.parentField!
  const extras = new Map((ctx.run.extras ?? []).map((e) => [e.name, e]))
  const cols = ctx.defs.flatMap((d) => d.columns.map((c) => c.name))
  const desc = new Set((await query(`DESCRIBE result`)).map((r) => String(r.column_name)))
  if (!desc.has(p)) return null
  const moe = [...extras.values()].filter((e) => e.kind === 'moe' && desc.has(e.name)).map((e) => e.name)
  const sel = [
    ...cols.filter((c) => desc.has(c)).map((c) => `round(sum(${q(c)}), ${decimals}) AS ${q(c)}`),
    ...moe.map((m) => `round(sqrt(sum(pow(${q(m)}, 2))), ${decimals}) AS ${q(m)}`),
  ]
  const file = `rollup_${Date.now()}.csv`
  try {
    await exec(`COPY (SELECT ${q(p)}, count(*) AS zones, ${sel.join(', ')} FROM result GROUP BY ${q(p)} ORDER BY ${q(p)}) TO '${file}' (FORMAT CSV, HEADER)`)
    return await getFile(file)
  } finally {
    await dropFile(file)
  }
}

/** One format (kept for scripts and tests). */
export function exportResult(ctx: ExportContext, opts: ExportOptions): Promise<ExportOutput> {
  return exportBundle(ctx, { formats: [opts.format], crs: opts.crs, baseName: opts.baseName, decimals: opts.decimals, docs: opts.docs })
}

/** Output names each format would use, for showing shapefile renames before export. */
export function previewShortNames(names: string[]): { full: string; short: string }[] {
  const s = shortNames(names)
  return names.map((full, i) => ({ full, short: s[i] }))
}

/** Save a blob through the browser's download prompt. */
export function download(blob: Blob, fileName: string): void {
  const url = URL.createObjectURL(blob)
  const a = Object.assign(document.createElement('a'), { href: url, download: fileName })
  document.body.append(a)
  a.click()
  a.remove()
  setTimeout(() => URL.revokeObjectURL(url), 30_000)
}
