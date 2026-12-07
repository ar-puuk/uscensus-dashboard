import { describe, expect, it } from 'vitest'
import { checksMarkdown, runChecks, type Row } from './checks'

/** 40 ordinary zones. */
function base(): Row[] {
  return Array.from({ length: 40 }, (_, i) => {
    const hh = 100 + (i % 7) * 5
    const hhpop = Math.round(hh * (2.4 + (i % 5) * 0.05))
    const gq = i % 9 === 0 ? 10 : 0
    return { _zid: i + 1, TOTPOP: hhpop + gq, HHPOP: hhpop, GQPOP: gq, HH: hh, DU: Math.round(hh * 1.08) }
  })
}
const ids = (rep: ReturnType<typeof runChecks>, rule: string) => rep.findings.find((f) => f.rule.id === rule)?.ids ?? []

describe('automatic checks', () => {
  it('flags nothing on clean data, and does not judge unusual but possible values', () => {
    const rows = base()
    // A very large household size, a very dense zone and an almost empty one are the user's to judge, not errors.
    Object.assign(rows[20], { HH: 100, HHPOP: 900, TOTPOP: 900, GQPOP: 0, DU: 108 })
    Object.assign(rows[21], { HH: 10, HHPOP: 25, TOTPOP: 25, GQPOP: 0, DU: 400 })
    Object.assign(rows[22], { HH: 0, HHPOP: 0, TOTPOP: 0, GQPOP: 0, DU: 0 })
    expect(runChecks(rows).findings).toEqual([])
  })
  it('finds households without people and people without households', () => {
    const rows = base()
    Object.assign(rows[3], { HHPOP: 0, TOTPOP: 0, GQPOP: 0 })
    Object.assign(rows[4], { HH: 0, DU: 0 })
    const rep = runChecks(rows)
    expect(ids(rep, 'hhNoPeople')).toEqual([4])
    expect(ids(rep, 'peopleNoHh')).toEqual([5])
  })
  it('finds negatives, broken sums, and households above units', () => {
    const rows = base()
    rows[1].GQPOP = -5
    rows[2].TOTPOP = Number(rows[2].TOTPOP) + 50
    rows[5].DU = 20
    const rep = runChecks(rows)
    expect(ids(rep, 'negative')).toEqual([2])
    expect(ids(rep, 'partsPop')).toContain(3)
    expect(ids(rep, 'hhOverDu')).toEqual([6])
  })
  it('flags fewer than one person per household', () => {
    const rows = base()
    Object.assign(rows[7], { HHPOP: 40, TOTPOP: 40, GQPOP: 0 })
    expect(ids(runChecks(rows), 'pphBelowOne')).toEqual([8])
  })
  it('reports checks it cannot run instead of passing them', () => {
    const rows = base().map(({ HHPOP: _a, ...r }) => r)
    const rep = runChecks(rows)
    expect(rep.skipped.map((s) => s.rule)).toContain('Households but no people')
    expect(rep.missing).toEqual(['HHPOP'])
  })
})

describe('checksMarkdown', () => {
  it('lists the errors, then the user’s own selections with counts', () => {
    const rows = base()
    Object.assign(rows[3], { HHPOP: 0, TOTPOP: 0, GQPOP: 0 })
    const text = checksMarkdown(runChecks(rows), [{ name: 'Big households', sql: 'SELECT *\nFROM zone_fields\nWHERE HHPOP / HH > 5', count: 2 }]).join('\n')
    expect(text).toContain('## Zone checks')
    expect(text).toContain('- Households but no people: 1 of 40 zones.')
    expect(text).toContain('- Big households: `SELECT * FROM zone_fields WHERE HHPOP / HH > 5` returns 2 zones.')
    expect(checksMarkdown(runChecks(base())).join('\n')).toContain('No impossible values found')
  })
})
