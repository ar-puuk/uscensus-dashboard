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
