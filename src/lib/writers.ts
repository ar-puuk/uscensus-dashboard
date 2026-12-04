/**
 * Small, dependency-free writers for the formats DuckDB-WASM cannot write reliably itself.
 * Everything here is pure (bytes in, bytes out) so it can be tested without a browser.
 */

export type Ring = [number, number][]
/** A polygon is a list of rings: the first is the shell, the rest are holes. */
export type Polygon = Ring[]
export type Bbox = [number, number, number, number]

export type FieldType = 'int' | 'real' | 'text'
export interface Field {
  name: string
  type: FieldType
  /** Decimal places written for real fields. */
  decimals?: number
}
export type Value = number | string | null

// ---------------------------------------------------------------- WKB

/** Parse 2D WKB (Polygon or MultiPolygon, either byte order, ISO or EWKB type codes) into polygons. */
export function parseWkb(bytes: Uint8Array): Polygon[] {
  const dv = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength)
  let o = 0
  const readGeom = (): Polygon[] => {
    const le = dv.getUint8(o) === 1
    o += 1
    let type = dv.getUint32(o, le)
    o += 4
    const ewkbZ = (type & 0x80000000) !== 0
    const ewkbM = (type & 0x40000000) !== 0
    if (type & 0x20000000) o += 4 // EWKB SRID
    type &= 0x0fffffff
    const iso = Math.floor(type / 1000)
    const base = type % 1000
    const dims = 2 + Number(ewkbZ || iso === 1 || iso === 3) + Number(ewkbM || iso === 2 || iso === 3)
    const u32 = () => {
      const v = dv.getUint32(o, le)
      o += 4
      return v
    }
    const ring = (): Ring => {
      const n = u32()
      const pts: Ring = new Array(n)
      for (let i = 0; i < n; i++) {
        pts[i] = [dv.getFloat64(o, le), dv.getFloat64(o + 8, le)]
        o += 8 * dims
      }
      return pts
    }
    const polygon = (): Polygon => {
      const n = u32()
      const rings: Polygon = []
      for (let i = 0; i < n; i++) rings.push(ring())
      return rings
    }
    if (base === 3) return [polygon()]
    if (base === 6 || base === 7) {
      const n = u32()
      const out: Polygon[] = []
      for (let i = 0; i < n; i++) out.push(...readGeom())
      return out
    }
    throw new Error(`Unsupported geometry type ${type} in WKB (zones must be polygons).`)
  }
  return readGeom()
}

/** Signed area of a ring (positive = counter-clockwise in a y-up system). */
export function ringArea(r: Ring): number {
  let a = 0
  for (let i = 0, j = r.length - 1; i < r.length; j = i++) a += (r[j][0] - r[i][0]) * (r[j][1] + r[i][1])
  return a / 2
}

const closed = (r: Ring): Ring => {
  if (!r.length) return r
  const [a, b] = [r[0], r[r.length - 1]]
  return a[0] === b[0] && a[1] === b[1] ? r : [...r, a]
}

/** Orient rings: shells clockwise and holes counter-clockwise when `shellCw`, the reverse otherwise. */
export function orient(polys: Polygon[], shellCw: boolean): Polygon[] {
  return polys.map((p) =>
    p.map((r, i) => {
      const c = closed(r)
      const ccw = ringArea(c) > 0
      const wantCcw = i === 0 ? !shellCw : shellCw
      return ccw === wantCcw ? c : [...c].reverse()
    }),
  )
}

export function bboxOf(polys: Polygon[]): Bbox | null {
  let [x0, y0, x1, y1] = [Infinity, Infinity, -Infinity, -Infinity]
  for (const p of polys)
    for (const r of p)
      for (const [x, y] of r) {
        if (x < x0) x0 = x
        if (y < y0) y0 = y
        if (x > x1) x1 = x
        if (y > y1) y1 = y
      }
  return x0 === Infinity ? null : [x0, y0, x1, y1]
}

// ---------------------------------------------------------------- Field names

/**
 * dBASE field names: at most 10 ASCII characters, unique (case-insensitively, as most readers compare them).
 * Returns the new name for each input name, in order.
 */
export function shortNames(names: string[], max = 10): string[] {
  const used = new Set<string>()
  return names.map((n) => {
    let s = n.normalize('NFKD').replace(/[^\x20-\x7e]/g, '').replace(/[^A-Za-z0-9_]/g, '_') || 'FIELD'
    if (/^[0-9_]/.test(s)) s = 'F' + s
    let cand = s.slice(0, max)
    for (let i = 1; used.has(cand.toUpperCase()); i++) {
      const suffix = String(i)
      cand = s.slice(0, max - suffix.length) + suffix
    }
    used.add(cand.toUpperCase())
    return cand
  })
}

// ---------------------------------------------------------------- Shapefile

const enc = new TextEncoder()

/** Format a number for a dBASE N field, or null when it does not fit. */
function fmtNum(v: number, width: number, decimals: number): string | null {
  const s = v.toFixed(decimals)
  return s.length <= width ? s.padStart(width, ' ') : null
}

/** Encode text into at most `max` bytes without splitting a UTF-8 character. */
function clipUtf8(s: string, max: number): Uint8Array {
  const b = enc.encode(s)
  if (b.length <= max) return b
  let end = max
  while (end > 0 && (b[end] & 0xc0) === 0x80) end--
  return b.slice(0, end)
}

interface DbfColumn {
  name: string
  type: 'N' | 'C'
  width: number
  decimals: number
}

function dbfColumns(fields: Field[], rows: Value[][]): DbfColumn[] {
  return fields.map((f, j) => {
    if (f.type === 'text') {
      let w = 1
      for (const r of rows) if (r[j] != null) w = Math.max(w, clipUtf8(String(r[j]), 254).length)
      return { name: f.name, type: 'C', width: w, decimals: 0 }
    }
    const dec = f.type === 'int' ? 0 : Math.min(f.decimals ?? 4, 15)
    let w = 1
    for (const r of rows) {
      const v = r[j]
      if (typeof v === 'number' && Number.isFinite(v)) w = Math.max(w, v.toFixed(dec).length)
    }
    // Leave room for a sign and for values a reader might edit in later; 20 is the dBASE limit.
    return { name: f.name, type: 'N', width: Math.min(Math.max(w + 1, f.type === 'int' ? 10 : 12), 20), decimals: dec }
  })
}

export function writeDbf(fields: Field[], rows: Value[][], date = new Date()): Uint8Array {
  const cols = dbfColumns(fields, rows)
  const headerLen = 32 + 32 * cols.length + 1
  const recLen = 1 + cols.reduce((a, c) => a + c.width, 0)
  const buf = new Uint8Array(headerLen + recLen * rows.length + 1)
  const dv = new DataView(buf.buffer)
  buf[0] = 0x03
  buf[1] = date.getFullYear() - 1900
  buf[2] = date.getMonth() + 1
  buf[3] = date.getDate()
  dv.setUint32(4, rows.length, true)
  dv.setUint16(8, headerLen, true)
  dv.setUint16(10, recLen, true)
  // Byte 29 (language driver) stays 0: the .cpg file declares UTF-8.
  cols.forEach((c, i) => {
    const at = 32 + 32 * i
    buf.set(enc.encode(c.name).slice(0, 10), at)
    buf[at + 11] = c.type.charCodeAt(0)
    buf[at + 16] = c.width
    buf[at + 17] = c.decimals
  })
  buf[headerLen - 1] = 0x0d
  let o = headerLen
  for (const r of rows) {
    buf[o++] = 0x20
    cols.forEach((c, j) => {
      const v = r[j]
      buf.fill(0x20, o, o + c.width)
      if (c.type === 'C') {
        if (v != null) buf.set(clipUtf8(String(v), c.width), o)
      } else if (typeof v === 'number' && Number.isFinite(v)) {
        const s = fmtNum(v, c.width, c.decimals)
        if (s) buf.set(enc.encode(s), o)
        else buf.fill(0x2a, o, o + c.width) // '*' marks an overflow, as dBASE does
      }
      o += c.width
    })
  }
  buf[o] = 0x1a
  return buf
}

/** Polygon shapefile (.shp, .shx, .dbf). Rings are re-oriented as the format requires (shells clockwise). */
export function writeShapefile(geoms: (Polygon[] | null)[], fields: Field[], rows: Value[][]): { shp: Uint8Array; shx: Uint8Array; dbf: Uint8Array } {
  const shapes = geoms.map((g) => (g && g.length ? orient(g, true) : null))
  const sizes = shapes.map((s) => {
    if (!s) return 4
    const parts = s.reduce((a, p) => a + p.length, 0)
    const pts = s.reduce((a, p) => a + p.reduce((b, r) => b + r.length, 0), 0)
    return 44 + 4 * parts + 16 * pts
  })
  const shpLen = 100 + sizes.reduce((a, n) => a + 8 + n, 0)
  const shxLen = 100 + 8 * shapes.length
  const shp = new Uint8Array(shpLen)
  const shx = new Uint8Array(shxLen)
  const sv = new DataView(shp.buffer)
  const xv = new DataView(shx.buffer)

  let all: Bbox | null = null
  for (const s of shapes) {
    const b = s && bboxOf(s)
    if (b) all = all ? [Math.min(all[0], b[0]), Math.min(all[1], b[1]), Math.max(all[2], b[2]), Math.max(all[3], b[3])] : b
  }
  const header = (dv: DataView, len: number) => {
    dv.setInt32(0, 9994, false)
    dv.setInt32(24, len / 2, false)
    dv.setInt32(28, 1000, true)
    dv.setInt32(32, 5, true)
    const b = all ?? [0, 0, 0, 0]
    b.forEach((v, i) => dv.setFloat64(36 + 8 * i, v, true))
  }
  header(sv, shpLen)
  header(xv, shxLen)

  let o = 100
  shapes.forEach((s, i) => {
    xv.setInt32(100 + 8 * i, o / 2, false)
    xv.setInt32(104 + 8 * i, sizes[i] / 2, false)
    sv.setInt32(o, i + 1, false)
    sv.setInt32(o + 4, sizes[i] / 2, false)
    o += 8
    if (!s) {
      sv.setInt32(o, 0, true)
      o += 4
      return
    }
    const rings = s.flat()
    const b = bboxOf(s)!
    sv.setInt32(o, 5, true)
    b.forEach((v, k) => sv.setFloat64(o + 4 + 8 * k, v, true))
    sv.setInt32(o + 36, rings.length, true)
    sv.setInt32(o + 40, rings.reduce((a, r) => a + r.length, 0), true)
    o += 44
    let start = 0
    for (const r of rings) {
      sv.setInt32(o, start, true)
      o += 4
      start += r.length
    }
    for (const r of rings)
      for (const [x, y] of r) {
        sv.setFloat64(o, x, true)
        sv.setFloat64(o + 8, y, true)
        o += 16
      }
  })
  return { shp, shx, dbf: writeDbf(fields, rows) }
}

// ---------------------------------------------------------------- GeoPackage geometry

/** ISO WKB (little-endian) for a MultiPolygon. */
export function multiPolygonWkb(polys: Polygon[]): Uint8Array {
  let n = 9
  for (const p of polys) {
    n += 9
    for (const r of p) n += 4 + 16 * r.length
  }
  const b = new Uint8Array(n)
  const dv = new DataView(b.buffer)
  let o = 0
  const head = (type: number, count: number) => {
    b[o] = 1
    dv.setUint32(o + 1, type, true)
    dv.setUint32(o + 5, count, true)
    o += 9
  }
  head(6, polys.length)
  for (const p of polys) {
    head(3, p.length)
    for (const r of p) {
      dv.setUint32(o, r.length, true)
      o += 4
      for (const [x, y] of r) {
        dv.setFloat64(o, x, true)
        dv.setFloat64(o + 8, y, true)
        o += 16
      }
    }
  }
  return b
}

/** GeoPackage binary geometry: "GP" header with an XY envelope, then WKB. */
export function gpkgGeometry(polys: Polygon[] | null, srsId: number): Uint8Array {
  const empty = !polys || !polys.length
  const wkb = multiPolygonWkb(polys ?? [])
  const env = empty ? null : bboxOf(polys!)
  const head = 8 + (env ? 32 : 0)
  const out = new Uint8Array(head + wkb.length)
  const dv = new DataView(out.buffer)
  out[0] = 0x47
  out[1] = 0x50
  out[2] = 0
  // flags: little-endian (bit 0), envelope type 1 = [minx, maxx, miny, maxy] (bits 1–3), empty (bit 4)
  out[3] = 0x01 | (env ? 1 << 1 : 0) | (empty ? 1 << 4 : 0)
  dv.setInt32(4, srsId, true)
  if (env) {
    dv.setFloat64(8, env[0], true)
    dv.setFloat64(16, env[2], true)
    dv.setFloat64(24, env[1], true)
    dv.setFloat64(32, env[3], true)
  }
  out.set(wkb, head)
  return out
}

// ---------------------------------------------------------------- Text formats

export function csvCell(v: Value): string {
  if (v == null) return ''
  const s = String(v)
  return /[",\r\n]/.test(s) ? `"${s.replaceAll('"', '""')}"` : s
}

const xml = (s: string) => s.replace(/[<>&"']/g, (c) => ({ '<': '&lt;', '>': '&gt;', '&': '&amp;', '"': '&quot;', "'": '&apos;' })[c]!)

/** KML 2.2 document. Coordinates must be lon/lat (EPSG:4326). */
export function writeKml(name: string, geoms: (Polygon[] | null)[], fields: Field[], rows: Value[][], nameField: number): string {
  const coord = (r: Ring) => r.map(([x, y]) => `${+x.toFixed(7)},${+y.toFixed(7)}`).join(' ')
  const out: string[] = [
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<kml xmlns="http://www.opengis.net/kml/2.2">',
    `<Document><name>${xml(name)}</name>`,
    '<Style id="zone"><LineStyle><color>ff4d9aff</color><width>1</width></LineStyle><PolyStyle><color>334d9aff</color></PolyStyle></Style>',
    `<Schema name="${xml(name)}" id="s">${fields.map((f) => `<SimpleField name="${xml(f.name)}" type="${f.type === 'text' ? 'string' : f.type === 'int' ? 'int' : 'double'}"/>`).join('')}</Schema>`,
  ]
  geoms.forEach((g, i) => {
    const r = rows[i]
    const data = fields.map((f, j) => (r[j] == null ? '' : `<SimpleData name="${xml(f.name)}">${xml(String(r[j]))}</SimpleData>`)).join('')
    const polys = g ? orient(g, false) : []
    const geom = polys
      .map(
        (p) =>
          `<Polygon><outerBoundaryIs><LinearRing><coordinates>${coord(p[0])}</coordinates></LinearRing></outerBoundaryIs>` +
          p.slice(1).map((h) => `<innerBoundaryIs><LinearRing><coordinates>${coord(h)}</coordinates></LinearRing></innerBoundaryIs>`).join('') +
          '</Polygon>',
      )
      .join('')
    out.push(
      `<Placemark><name>${xml(String(r[nameField] ?? ''))}</name><styleUrl>#zone</styleUrl>` +
        `<ExtendedData><SchemaData schemaUrl="#s">${data}</SchemaData></ExtendedData>` +
        (polys.length > 1 ? `<MultiGeometry>${geom}</MultiGeometry>` : geom) +
        '</Placemark>',
    )
  })
  out.push('</Document></kml>')
  return out.join('\n')
}

/** GeoJSON geometry for polygons (RFC 7946 winding: shells counter-clockwise). */
export function geojsonGeometry(polys: Polygon[] | null, digits = 7): GeoJSON.Geometry | null {
  if (!polys || !polys.length) return null
  const f = 10 ** digits
  const round = (r: Ring) => r.map(([x, y]) => [Math.round(x * f) / f, Math.round(y * f) / f])
  const o = orient(polys, false).map((p) => p.map(round))
  return o.length === 1 ? { type: 'Polygon', coordinates: o[0] } : { type: 'MultiPolygon', coordinates: o }
}

// ---------------------------------------------------------------- XLSX

export interface Sheet {
  name: string
  fields: Field[]
  rows: Value[][]
}

const xmlEsc = (s: string) =>
  s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;').replace(/[\u0000-\u0008\u000B\u000C\u000E-\u001F]/g, '')

/** Spreadsheet column letters: 0 → A, 26 → AA. */
export function colLetter(i: number): string {
  let s = ''
  for (let n = i + 1; n > 0; n = Math.floor((n - 1) / 26)) s = String.fromCharCode(65 + ((n - 1) % 26)) + s
  return s
}

/**
 * Minimal Office Open XML workbook: one worksheet per sheet, a bold frozen header row, numbers as numbers and text
 * as inline strings. Returns the parts to zip (the caller owns compression), keyed by path.
 */
export function xlsxParts(sheets: Sheet[], enc: (s: string) => Uint8Array): Record<string, Uint8Array> {
  const names = sheets.map((s, i) => xmlEsc(s.name.replace(/[[\]:*?/\\]/g, ' ').slice(0, 31) || `Sheet${i + 1}`))
  const parts: Record<string, string> = {
    '[Content_Types].xml':
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' +
      '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' +
      '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>' +
      '<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>' +
      sheets.map((_, i) => `<Override PartName="/xl/worksheets/sheet${i + 1}.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>`).join('') +
      '</Types>',
    '_rels/.rels':
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
      '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>',
    'xl/workbook.xml':
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets>' +
      names.map((n, i) => `<sheet name="${n}" sheetId="${i + 1}" r:id="rId${i + 1}"/>`).join('') +
      '</sheets></workbook>',
    'xl/_rels/workbook.xml.rels':
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
      sheets.map((_, i) => `<Relationship Id="rId${i + 1}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet${i + 1}.xml"/>`).join('') +
      `<Relationship Id="rId${sheets.length + 1}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/></Relationships>`,
    'xl/styles.xml':
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">' +
      '<fonts count="2"><font><sz val="11"/><name val="Calibri"/></font><font><b/><sz val="11"/><name val="Calibri"/></font></fonts>' +
      '<fills count="2"><fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill></fills>' +
      '<borders count="1"><border><left/><right/><top/><bottom/><diagonal/></border></borders>' +
      '<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>' +
      '<cellXfs count="2"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/><xf numFmtId="0" fontId="1" fillId="0" borderId="0" xfId="0" applyFont="1"/></cellXfs>' +
      '<cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles></styleSheet>',
  }
  sheets.forEach((s, i) => {
    const cell = (v: Value, r: number, c: number, style = '') => {
      const ref = `${colLetter(c)}${r}`
      if (v == null || v === '') return ''
      if (typeof v === 'number') return Number.isFinite(v) ? `<c r="${ref}"${style}><v>${v}</v></c>` : ''
      return `<c r="${ref}"${style} t="inlineStr"><is><t xml:space="preserve">${xmlEsc(String(v))}</t></is></c>`
    }
    const head = `<row r="1">${s.fields.map((f, c) => cell(f.name, 1, c, ' s="1"')).join('')}</row>`
    const body = s.rows.map((row, r) => `<row r="${r + 2}">${row.map((v, c) => cell(v, r + 2, c)).join('')}</row>`).join('')
    parts[`xl/worksheets/sheet${i + 1}.xml`] =
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?><worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">' +
      '<sheetViews><sheetView workbookViewId="0"><pane ySplit="1" topLeftCell="A2" activePane="bottomLeft" state="frozen"/></sheetView></sheetViews>' +
      `<sheetData>${head}${body}</sheetData></worksheet>`
  })
  return Object.fromEntries(Object.entries(parts).map(([k, v]) => [k, enc(v)]))
}
