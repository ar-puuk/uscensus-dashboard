import { describe, expect, it } from 'vitest'
import { highlight, tokenize } from './sqlhl'

const kinds = (s: string, f: string[] = []) => tokenize(s, new Set(f.map((x) => x.toUpperCase()))).filter((t) => t.kind !== 'ws').map((t) => `${t.kind}:${t.text}`)

describe('tokenize', () => {
  it('classifies keywords, fields, numbers, strings and functions', () => {
    expect(kinds("SELECT * FROM zone_fields WHERE TOTPOP / NULLIF(ACRES, 0) >= 4.5 AND NAME = 'O''Neil'", ['TOTPOP', 'ACRES', 'NAME'])).toEqual([
      'kw:SELECT', 'op:*', 'kw:FROM', 'id:zone_fields', 'kw:WHERE', 'field:TOTPOP', 'op:/', 'fn:NULLIF', 'op:(', 'field:ACRES', 'op:,', 'num:0', 'op:)', 'op:>', 'op:=', 'num:4.5', 'kw:AND', 'field:NAME', 'op:=', "str:'O''Neil'",
    ])
  })
  it('keeps every character, so the overlay lines up with the text', () => {
    const sql = "select  *\nfrom t -- note\nwhere a<>'x"
    expect(tokenize(sql).map((t) => t.text).join('')).toBe(sql)
  })
})

describe('highlight', () => {
  it('escapes markup in the query', () => {
    expect(highlight("WHERE a < 1 AND b = '<b>'")).not.toMatch(/<b>/)
    expect(highlight('a<b')).toContain('&lt;')
  })
})
