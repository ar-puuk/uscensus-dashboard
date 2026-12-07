import { describe, expect, it } from 'vitest'
import { configFor, DEFAULT_CONFIG, robustScores, runChecks, type Row } from './checks'

/** 40 ordinary zones, so the robust screens have something to compare with. */
function base(): Row[] {
  return Array.from({ length: 40 }, (_, i) => {
    const hh = 100 + (i % 7) * 5
    const hhpop = Math.round(hh * (2.4 + (i % 5) * 0.05))
    const gq = i % 9 === 0 ? 10 : 0
    return { _zid: i + 1, TOTPOP: hhpop + gq, HHPOP: hhpop, GQPOP: gq, HH: hh, DU: Math.round(hh * 1.08) }
  })
}
const ids = (rep: ReturnType<typeof runChecks>, rule: string) => rep.findings.find((f) => f.rule.id === rule)?.ids ?? []
const area = (rows: Row[], km2 = 1) => new Map(rows.map((r) => [Number(r._zid), km2]))

describe('consistency checks', () => {
  it('flags nothing on clean data', () => {
    const rows = base()
    expect(runChecks(rows, { areaKm2: area(rows) }).findings).toEqual([])
  })
  it('finds households without people and people without households', () => {
    const rows = base()
    Object.assign(rows[3], { HHPOP: 0, TOTPOP: 0, GQPOP: 0 })
    Object.assign(rows[4], { HH: 0, DU: 0 })
    const rep = runChecks(rows)
    expect(ids(rep, 'hhNoPeople')).toEqual([4])
    expect(ids(rep, 'peopleNoHh')).toEqual([5])
  })
  it('finds zones with no data, negatives, broken sums, and households above units', () => {
    const rows = base()
    Object.assign(rows[0], { TOTPOP: 0, HHPOP: 0, GQPOP: 0, HH: 0, DU: 0 })
    rows[1].GQPOP = -5
    rows[2].TOTPOP = Number(rows[2].TOTPOP) + 50
    rows[5].DU = 20
    const rep = runChecks(rows)
    expect(ids(rep, 'noData')).toEqual([1])
    expect(ids(rep, 'negative')).toEqual([2])
    expect(ids(rep, 'partsPop')).toContain(3)
    expect(ids(rep, 'hhOverDu')).toEqual([6])
  })
  it('flags fewer than one person per household', () => {
    const rows = base()
    Object.assign(rows[7], { HHPOP: 40, TOTPOP: 40, GQPOP: 0 })
    expect(ids(runChecks(rows), 'pphBelowOne')).toEqual([8])
  })
})

describe('profiles and screens', () => {
  it('applies the Georgia limit only to that profile, and only to zones with enough households', () => {
    const rows = base()
    Object.assign(rows[10], { HH: 100, HHPOP: 900, TOTPOP: 900, GQPOP: 0, DU: 108 })
    Object.assign(rows[11], { HH: 3, HHPOP: 30, TOTPOP: 30, GQPOP: 0, DU: 4 })
    expect(ids(runChecks(rows, { config: DEFAULT_CONFIG }), 'pphMax')).toEqual([])
    expect(ids(runChecks(rows, { config: configFor('ga') }), 'pphMax')).toEqual([11])
  })
  it('flags the Virginia study-area limit', () => {
    const rows = base().map((r) => ({ ...r, HHPOP: Number(r.HH) * 1.5, TOTPOP: Number(r.HH) * 1.5, GQPOP: 0 }))
    const rep = runChecks(rows, { config: configFor('va') })
    expect(rep.region.find((x) => x.label === 'Persons per household')?.ok).toBe(false)
    expect(runChecks(base(), { config: configFor('va') }).region[0].ok).toBe(true)
  })
  it('finds household-size and density outliers by robust score, not by a fixed number', () => {
    const rows = base()
    Object.assign(rows[20], { HH: 100, HHPOP: 700, TOTPOP: 700, GQPOP: 0, DU: 108 })
    const rep = runChecks(rows, { areaKm2: area(rows, 1) })
    expect(ids(rep, 'pphOutlier')).toEqual([21])
    const clean = base()
    const small = area(clean, 1)
    small.set(31, 0.005)
    expect(ids(runChecks(clean, { areaKm2: small }), 'popDensityOutlier')).toEqual([31])
  })
  it('reports rules it cannot run instead of passing them', () => {
    const rows = base().map(({ HHPOP: _a, ...r }) => r)
    const rep = runChecks(rows)
    expect(rep.skipped.map((s) => s.rule)).toContain('Households without people')
    expect(rep.missing).toEqual(['HHPOP'])
    const few = base().slice(0, 5)
    expect(runChecks(few).skipped.some((s) => /at least 20 zones/.test(s.why))).toBe(true)
  })
  it('flags group-quarters-heavy zones as information only', () => {
    const rows = base()
    Object.assign(rows[2], { HH: 10, DU: 12, HHPOP: 20, GQPOP: 900, TOTPOP: 920 })
    const f = runChecks(rows).findings.find((x) => x.rule.id === 'gqHeavy')
    expect(f?.ids).toEqual([3])
    expect(f?.rule.severity).toBe('info')
  })
})

describe('robustScores', () => {
  it('returns nothing when every value is the same', () => {
    expect(robustScores([1, 1, 1, 1].map((v, id) => ({ id, v }))).size).toBe(0)
  })
})

describe('checksMarkdown', () => {
  it('lists the profile, flagged rules, skipped rules and study-area rates', async () => {
    const { checksMarkdown } = await import('./checks')
    const rows = base()
    Object.assign(rows[3], { HHPOP: 0, TOTPOP: 0, GQPOP: 0 })
    const text = checksMarkdown(runChecks(rows, { config: configFor('ga') })).join('\n')
    expect(text).toContain('## Reasonableness checks')
    expect(text).toContain('Georgia DOT')
    expect(text).toContain('more than 7 persons per household')
    expect(text).toContain('- Households without people: 1 of 40 zones.')
    expect(text).toMatch(/Study area: Persons per household/)
  })
})
