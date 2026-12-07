import { describe, expect, it } from 'vitest'
import { builderSql, combine, fieldRef, guardExpr, guardSql, literal } from './select'

describe('guardExpr', () => {
  it('accepts a condition', () => {
    expect(guardExpr('HHPOP / NULLIF(HH, 0) > 5 AND TOTPOP / ACRES > 20')).toBeNull()
    expect(guardExpr("NAME LIKE 'A;B%'".replace(';', ''))).toBeNull()
  })
  it('refuses empty text, extra statements, comments and unbalanced brackets or quotes', () => {
    expect(guardExpr('  ')).toMatch(/Write a condition/)
    expect(guardExpr('HH > 0; DROP TABLE result')).toMatch(/semicolons/)
    expect(guardExpr('HH > 0 -- note')).toMatch(/Comments/)
    expect(guardExpr('(HH > 0')).toMatch(/not closed/)
    expect(guardExpr('HH > 0)')).toMatch(/no opening/)
    expect(guardExpr("NAME = 'x")).toMatch(/quote/)
  })
  it('ignores brackets inside quotes', () => {
    expect(guardExpr("NAME = '('")).toBeNull()
  })
})

describe('builderSql', () => {
  it('writes a full statement the SQL view can show and edit', () => {
    expect(builderSql(' HH > 0 ')).toBe('SELECT *\nFROM zone_fields\nWHERE HH > 0')
    expect(builderSql('')).toBe('SELECT *\nFROM zone_fields')
  })
})

describe('guardSql', () => {
  it('accepts one statement, with or without a closing semicolon', () => {
    expect(guardSql('SELECT 1')).toBeNull()
    expect(guardSql('SELECT 1;  ')).toBeNull()
    expect(guardSql("SELECT ';' AS x")).toBeNull()
  })
  it('refuses empty text and more than one statement', () => {
    expect(guardSql('  ')).toMatch(/Write a query/)
    expect(guardSql('SELECT 1; DROP TABLE result')).toMatch(/one statement/)
  })
})

describe('combine', () => {
  it('follows the selection methods', () => {
    expect(combine('select', [1, 2], [2, 3]).sort()).toEqual([2, 3])
    expect(combine('add', [1, 2], [2, 3]).sort()).toEqual([1, 2, 3])
    expect(combine('remove', [1, 2], [2, 3])).toEqual([1])
    expect(combine('within', [1, 2], [2, 3])).toEqual([2])
  })
})

describe('literals', () => {
  it('quotes text and leaves numbers', () => {
    expect(literal(5)).toBe('5')
    expect(literal("O'Neil")).toBe("'O''Neil'")
    expect(literal(null)).toBe('NULL')
    expect(fieldRef('TOTPOP')).toBe('TOTPOP')
    expect(fieldRef('total pop')).toBe('"total pop"')
  })
})
