import { describe, expect, it } from 'vitest'
import { bboxOf, csvCell, gpkgGeometry, multiPolygonWkb, orient, parseWkb, ringArea, shortNames, writeDbf, writeShapefile, type Polygon } from './writers'

const square = (x: number, y: number, s: number): [number, number][] => [
  [x, y],
  [x + s, y],
  [x + s, y + s],
  [x, y + s],
  [x, y],
] // counter-clockwise
const withHole: Polygon = [square(0, 0, 10), square(2, 2, 2)]

describe('shortNames', () => {
  it('keeps short names and cuts long ones to 10 unique characters', () => {
    expect(shortNames(['TAZID', 'HH_INC_LT15K', 'HH_INC_LT25K', 'HH_INC_LT35K'])).toEqual(['TAZID', 'HH_INC_LT1', 'HH_INC_LT2', 'HH_INC_LT3'])
  })
  it('dedupes after cutting, case-insensitively', () => {
    expect(shortNames(['POP_AGE_00_04', 'POP_AGE_00_09', 'pop_age_00_14'])).toEqual(['POP_AGE_00', 'POP_AGE_01', 'pop_age_02'])
  })
  it('makes names ASCII and starts them with a letter', () => {
    expect(shortNames(['Año 2020', '2nd', 'a-b'])).toEqual(['Ano_2020', 'F2nd', 'a_b'])
  })
  it('handles many collisions', () => {
    const out = shortNames(Array.from({ length: 120 }, (_, i) => `LONGPREFIX_${i}`))
    expect(new Set(out.map((s) => s.toUpperCase())).size).toBe(120)
    expect(Math.max(...out.map((s) => s.length))).toBeLessThanOrEqual(10)
  })
})

describe('geometry', () => {
  it('orients shells and holes', () => {
    const [cw] = orient([withHole], true)
    expect(ringArea(cw[0])).toBeLessThan(0)
    expect(ringArea(cw[1])).toBeGreaterThan(0)
    const [ccw] = orient([withHole], false)
    expect(ringArea(ccw[0])).toBeGreaterThan(0)
    expect(ringArea(ccw[1])).toBeLessThan(0)
  })
  it('round-trips WKB', () => {
    const polys = [withHole, [square(20, 20, 1)]]
    expect(parseWkb(multiPolygonWkb(polys))).toEqual(polys)
  })
  it('reads big-endian and Z polygons', () => {
    // Big-endian Polygon Z (ISO 1003) with one ring of 4 points.
    const buf = new DataView(new ArrayBuffer(1 + 4 + 4 + 4 + 4 * 24))
    buf.setUint8(0, 0)
    buf.setUint32(1, 1003)
    buf.setUint32(5, 1)
    buf.setUint32(9, 4)
    ;[[0, 0], [1, 0], [0, 1], [0, 0]].forEach(([x, y], i) => {
      buf.setFloat64(13 + 24 * i, x)
      buf.setFloat64(21 + 24 * i, y)
      buf.setFloat64(29 + 24 * i, 99)
    })
    expect(parseWkb(new Uint8Array(buf.buffer))).toEqual([[[[0, 0], [1, 0], [0, 1], [0, 0]]]])
  })
  it('writes a GeoPackage header with an envelope', () => {
    const g = gpkgGeometry([withHole], 26912)
    const dv = new DataView(g.buffer)
    expect([g[0], g[1], g[2], g[3]]).toEqual([0x47, 0x50, 0, 0x03])
    expect(dv.getInt32(4, true)).toBe(26912)
    expect([dv.getFloat64(8, true), dv.getFloat64(16, true), dv.getFloat64(24, true), dv.getFloat64(32, true)]).toEqual([0, 10, 0, 10])
    expect(parseWkb(g.subarray(40))).toEqual([withHole])
    expect(gpkgGeometry(null, 4326)[3] & 0x10).toBe(0x10)
  })
  it('computes bounding boxes', () => {
    expect(bboxOf([withHole, [square(20, 20, 1)]])).toEqual([0, 0, 21, 21])
    expect(bboxOf([])).toBeNull()
  })
})

describe('dBASE', () => {
  it('writes header, fields and records', () => {
    const dbf = writeDbf(
      [
        { name: 'ID', type: 'int' },
        { name: 'NAME', type: 'text' },
        { name: 'V', type: 'real', decimals: 2 },
      ],
      [
        [1, 'Ñandú', 1.234],
        [22, null, null],
      ],
      new Date(2026, 11, 3),
    )
    const dv = new DataView(dbf.buffer)
    expect(dbf[0]).toBe(3)
    expect([dbf[1], dbf[2], dbf[3]]).toEqual([126, 12, 3])
    expect(dv.getUint32(4, true)).toBe(2)
    const headerLen = dv.getUint16(8, true)
    const recLen = dv.getUint16(10, true)
    expect(headerLen).toBe(32 + 32 * 3 + 1)
    expect(dbf.length).toBe(headerLen + 2 * recLen + 1)
    expect(dbf[dbf.length - 1]).toBe(0x1a)
    const rec = new TextDecoder().decode(dbf.subarray(headerLen, headerLen + recLen))
    expect(rec.startsWith(' ')).toBe(true)
    expect(rec).toContain('Ñandú')
    expect(rec.trimEnd().endsWith('1.23')).toBe(true)
  })
})

describe('shapefile', () => {
  it('has consistent .shp and .shx lengths and offsets', () => {
    const { shp, shx } = writeShapefile([[withHole], null, [[square(5, 5, 1)]]], [{ name: 'ID', type: 'int' }], [[1], [2], [3]])
    const s = new DataView(shp.buffer)
    const x = new DataView(shx.buffer)
    expect(s.getInt32(0, false)).toBe(9994)
    expect(s.getInt32(24, false) * 2).toBe(shp.length)
    expect(x.getInt32(24, false) * 2).toBe(shx.length)
    expect(shx.length).toBe(100 + 8 * 3)
    for (let i = 0; i < 3; i++) {
      const off = x.getInt32(100 + 8 * i, false) * 2
      expect(s.getInt32(off, false)).toBe(i + 1)
      expect(s.getInt32(off + 4, false)).toBe(x.getInt32(104 + 8 * i, false))
    }
    // Second record is a null shape.
    expect(s.getInt32(x.getInt32(108, false) * 2 + 8, true)).toBe(0)
  })
})

describe('csv', () => {
  it('quotes only when needed', () => {
    expect(csvCell('a')).toBe('a')
    expect(csvCell('a,b')).toBe('"a,b"')
    expect(csvCell('say "hi"')).toBe('"say ""hi"""')
    expect(csvCell(null)).toBe('')
  })
})

describe('xlsx', () => {
  it('writes letters, a header row and typed cells', async () => {
    const { colLetter, xlsxParts } = await import('./writers')
    expect([0, 25, 26, 701, 702].map(colLetter)).toEqual(['A', 'Z', 'AA', 'ZZ', 'AAA'])
    const parts = xlsxParts([{ name: 'zones', fields: [{ name: 'ID', type: 'text' }, { name: 'POP', type: 'int' }], rows: [['a<b', 12], [null, 3.5]] }], (s) => new TextEncoder().encode(s))
    const sheet = new TextDecoder().decode(parts['xl/worksheets/sheet1.xml'])
    expect(sheet).toContain('<c r="A1" s="1" t="inlineStr"><is><t xml:space="preserve">ID</t></is></c>')
    expect(sheet).toContain('a&lt;b')
    expect(sheet).toContain('<c r="B2"><v>12</v></c>')
    expect(sheet).toContain('<c r="B3"><v>3.5</v></c>')
    expect(Object.keys(parts)).toContain('[Content_Types].xml')
  })
})
