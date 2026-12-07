import { describe, expect, it } from 'vitest'
import { compile, emptyCondition, type Condition } from './conditions'

const types = new Map<string, 'number' | 'text' | 'other'>([['HH', 'number'], ['HHPOP', 'number'], ['TOTPOP', 'number'], ['NAME', 'text']])
const c = (o: Partial<Condition>): Condition => ({ ...emptyCondition('HH'), ...o })

describe('compile', () => {
  it('compiles a comparison, a ratio and a field-to-field comparison', () => {
    expect(compile([c({ field: 'HH', cmp: 'gt', value: '100' })], 'AND', types).sql).toBe('HH > 100')
    expect(compile([c({ field: 'HHPOP', divideBy: 'HH', cmp: 'gte', value: '4.5' })], 'AND', types).sql).toBe('HHPOP / NULLIF(HH, 0) >= 4.5')
    expect(compile([c({ field: 'HH', cmp: 'gt', value: '', rhsField: 'TOTPOP' })], 'AND', types).sql).toBe('HH > TOTPOP')
  })
  it('joins rows, and brackets them for OR', () => {
    const rows = [c({ cmp: 'gt', value: '5' }), c({ field: 'TOTPOP', cmp: 'lt', value: '1,000' })]
    expect(compile(rows, 'AND', types).sql).toBe('HH > 5 AND TOTPOP < 1000')
    expect(compile(rows, 'OR', types).sql).toBe('(HH > 5) OR (TOTPOP < 1000)')
  })
  it('handles between, missing values and text', () => {
    expect(compile([c({ cmp: 'between', value: '1', value2: '9' })], 'AND', types).sql).toBe('HH BETWEEN 1 AND 9')
    expect(compile([c({ cmp: 'isnull' })], 'AND', types).sql).toBe('HH IS NULL')
    expect(compile([c({ field: 'NAME', cmp: 'contains', value: "50%_off" })], 'AND', types).sql).toBe("NAME ILIKE '%50\\%\\_off%' ESCAPE '\\'")
    expect(compile([c({ field: 'NAME', cmp: 'eq', value: "O'Neil" })], 'AND', types).sql).toBe("NAME = 'O''Neil'")
  })
  it('lists unfinished rows and leaves them out', () => {
    const r = compile([c({ cmp: 'gt', value: 'abc' }), c({ field: '' }), c({ cmp: 'lt', value: '3' })], 'AND', types)
    expect(r.sql).toBe('HH < 3')
    expect(r.problems.map((p) => p.row)).toEqual([0, 1])
  })
})

import { parseSql } from './conditions'
describe('parseSql', () => {
  const known = new Map<string, unknown>([['HH', 1], ['HHPOP', 1], ['TOTPOP', 1], ['NAME', 1], ['ACRES', 1]])
  const sqlOf = (rows: Condition[], join: 'AND' | 'OR' = 'AND') => `SELECT *\nFROM zone_fields\nWHERE ${compile(rows, join, types).sql}`
  it('reads back what the builder writes', () => {
    const rows: Condition[] = [
      c({ field: 'HHPOP', divideBy: 'HH', cmp: 'gte', value: '4.5' }),
      c({ field: 'TOTPOP', cmp: 'between', value: '1', value2: '9' }),
      c({ field: 'NAME', cmp: 'contains', value: '50%_off' }),
      c({ field: 'HH', cmp: 'gt', value: '', rhsField: 'TOTPOP' }),
      c({ field: 'HH', cmp: 'isnull' }),
    ]
    for (const join of ['AND', 'OR'] as const) {
      const back = parseSql(sqlOf(rows, join), known)!
      expect(back.join).toBe(join)
      expect(compile(back.conds, back.join, types).sql).toBe(compile(rows, join, types).sql)
    }
  })
  it('accepts hand-typed spacing and no WHERE', () => {
    expect(parseSql('select * from zone_fields where TOTPOP>5000', known)!.conds[0]).toMatchObject({ field: 'TOTPOP', cmp: 'gt', value: '5000' })
    expect(parseSql('SELECT * FROM zone_fields', known)!.conds).toHaveLength(1)
  })
  it('declines what the builder cannot show', () => {
    expect(parseSql('SELECT TAZID FROM zone_fields WHERE HH > 1', known)).toBeNull()
    expect(parseSql('SELECT * FROM zone_fields WHERE HH > 1 ORDER BY HH', known)).toBeNull()
    expect(parseSql('SELECT * FROM zone_fields WHERE HH > 1 AND HH < 5 OR HH = 9', known)).toBeNull()
    expect(parseSql('SELECT * FROM zone_fields WHERE sqrt(HH) > 1', known)).toBeNull()
    expect(parseSql('SELECT * FROM zone_fields WHERE NOPE > 1', known)).toBeNull()
  })
})
