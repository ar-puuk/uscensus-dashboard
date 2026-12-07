/**
 * The row builder for "Select by attributes": each row is `field [÷ field] comparison value-or-field`, rows are joined
 * by AND or OR, and the whole compiles to the same WHERE condition the expression editor takes. Nothing here is
 * specific to any dataset; it only knows column names and types.
 */
import { fieldRef, literal } from './select'

export type Comparison = 'eq' | 'ne' | 'gt' | 'gte' | 'lt' | 'lte' | 'between' | 'contains' | 'starts' | 'isnull' | 'notnull'

export const COMPARISONS: { id: Comparison; label: string; for: ('number' | 'text')[] }[] = [
  { id: 'eq', label: 'is', for: ['number', 'text'] },
  { id: 'ne', label: 'is not', for: ['number', 'text'] },
  { id: 'gt', label: 'is greater than', for: ['number'] },
  { id: 'gte', label: 'is at least', for: ['number'] },
  { id: 'lt', label: 'is less than', for: ['number'] },
  { id: 'lte', label: 'is at most', for: ['number'] },
  { id: 'between', label: 'is between', for: ['number'] },
  { id: 'contains', label: 'contains', for: ['text'] },
  { id: 'starts', label: 'starts with', for: ['text'] },
  { id: 'isnull', label: 'is missing', for: ['number', 'text'] },
  { id: 'notnull', label: 'is not missing', for: ['number', 'text'] },
]

export interface Condition {
  /** Left side: a field, optionally divided by another field (a ratio). */
  field: string
  divideBy?: string
  cmp: Comparison
  /** Right side: typed text (a number or words), or a field when `rhsField` is set. */
  value: string
  value2?: string
  rhsField?: string
}

export type Join = 'AND' | 'OR'

export interface Compiled {
  sql: string
  /** One message per row that cannot be compiled yet, by row index. */
  problems: { row: number; text: string }[]
}

const NUM = /^-?\d+(\.\d+)?$/

function side(c: Condition): string {
  const f = fieldRef(c.field)
  // A denominator of zero gives no ratio, not an error.
  return c.divideBy ? `${f} / NULLIF(${fieldRef(c.divideBy)}, 0)` : f
}

const SYMBOL: Partial<Record<Comparison, string>> = { eq: '=', ne: '<>', gt: '>', gte: '>=', lt: '<', lte: '<=' }

/** Compile rows to a condition. Rows that are not finished are listed in `problems` and left out. */
export function compile(rows: Condition[], join: Join, types: Map<string, 'number' | 'text' | 'other'>): Compiled {
  const parts: string[] = []
  const problems: Compiled['problems'] = []
  rows.forEach((c, i) => {
    const bad = (text: string) => void problems.push({ row: i, text })
    if (!c.field) return bad('Choose a field.')
    const type = types.get(c.field) ?? 'other'
    const lhs = side(c)
    if (c.cmp === 'isnull') return void parts.push(`${lhs} IS NULL`)
    if (c.cmp === 'notnull') return void parts.push(`${lhs} IS NOT NULL`)
    if (c.cmp === 'contains' || c.cmp === 'starts') {
      if (!c.value.trim()) return bad('Enter some text.')
      const esc = c.value.replace(/[\\%_]/g, (m) => `\\${m}`)
      return void parts.push(`${lhs} ILIKE ${literal(c.cmp === 'contains' ? `%${esc}%` : `${esc}%`)} ESCAPE '\\'`)
    }
    const val = (raw: string, field?: string): string | null => {
      if (field) return fieldRef(field)
      const t = raw.trim().replace(/,/g, '')
      if (!t) return null
      if (type === 'number' || c.divideBy) return NUM.test(t) ? t : null
      return literal(raw.trim())
    }
    if (c.cmp === 'between') {
      const a = val(c.value)
      const b = val(c.value2 ?? '')
      if (a == null || b == null) return bad('Enter two numbers.')
      return void parts.push(`${lhs} BETWEEN ${a} AND ${b}`)
    }
    const r = val(c.value, c.rhsField)
    if (r == null) return bad(type === 'number' || c.divideBy ? 'Enter a number, or choose a field.' : 'Enter a value.')
    parts.push(`${lhs} ${SYMBOL[c.cmp]} ${r}`)
  })
  const sql = parts.length > 1 ? parts.map((p) => (join === 'OR' ? `(${p})` : p)).join(` ${join} `) : (parts[0] ?? '')
  return { sql, problems }
}

export const emptyCondition = (field = ''): Condition => ({ field, cmp: 'gt', value: '' })

// ---- SQL back to rows -------------------------------------------------------------------------------------------

const STATEMENT = /^\s*SELECT\s+\*\s+FROM\s+zone_fields(?:\s+WHERE\s+([\s\S]+?))?\s*;?\s*$/i

/** Split at top-level AND / OR (outside quotes and brackets). A BETWEEN keeps its own AND. */
function splitTop(s: string): { parts: string[]; join: Join | 'MIXED' } {
  const parts: string[] = []
  const joins = new Set<string>()
  let depth = 0
  let quote = false
  let cur = ''
  let between = false
  for (let i = 0; i < s.length; i++) {
    const ch = s[i]
    if (ch === "'") quote = !quote
    else if (!quote) {
      if (ch === '(') depth++
      else if (ch === ')') depth--
      else if (depth === 0) {
        const m = /^\s+(AND|OR)\s+/i.exec(s.slice(i))
        if (m && /\s/.test(ch)) {
          const w = m[1].toUpperCase()
          if (w === 'AND' && between) between = false
          else {
            parts.push(cur)
            joins.add(w)
            cur = ''
            i += m[0].length - 1
            continue
          }
        }
        if (/\bBETWEEN\s*$/i.test(cur + ch)) between = true
      }
    }
    cur += ch
  }
  parts.push(cur)
  return { parts, join: joins.size > 1 ? 'MIXED' : ((([...joins][0] as Join) ?? 'AND') as Join) }
}

function unwrap(p: string): string {
  let t = p.trim()
  while (t.startsWith('(') && t.endsWith(')')) {
    let d = 0
    let q = false
    let whole = true
    for (let i = 0; i < t.length; i++) {
      if (t[i] === "'") q = !q
      else if (!q) {
        if (t[i] === '(') d++
        else if (t[i] === ')' && --d === 0 && i < t.length - 1) whole = false
      }
    }
    if (!whole) break
    t = t.slice(1, -1).trim()
  }
  return t
}

const OPS: Record<string, Comparison> = { '=': 'eq', '<>': 'ne', '>': 'gt', '>=': 'gte', '<': 'lt', '<=': 'lte' }

function parsePart(raw: string, known: Map<string, unknown>): Condition | null {
  const p = unwrap(raw)
  const m = /^(\w+)(?:\s*\/\s*NULLIF\(\s*(\w+)\s*,\s*0\s*\))?\s*([\s\S]*)$/.exec(p)
  if (!m || !known.has(m[1]) || (m[2] && !known.has(m[2]))) return null
  const base: Condition = { field: m[1], divideBy: m[2] || undefined, cmp: 'eq', value: '' }
  const rest = m[3].trim()
  if (/^IS\s+NOT\s+NULL$/i.test(rest)) return { ...base, cmp: 'notnull' }
  if (/^IS\s+NULL$/i.test(rest)) return { ...base, cmp: 'isnull' }
  const b = /^BETWEEN\s+(-?\d+(?:\.\d+)?)\s+AND\s+(-?\d+(?:\.\d+)?)$/i.exec(rest)
  if (b) return { ...base, cmp: 'between', value: b[1], value2: b[2] }
  const l = /^ILIKE\s+'((?:[^']|'')*)'(?:\s+ESCAPE\s+'\\')?$/i.exec(rest)
  if (l) {
    const pat = l[1].replace(/''/g, "'")
    const un = (x: string) => x.replace(/\\([\\%_])/g, '$1')
    if (pat.length > 1 && pat.startsWith('%') && pat.endsWith('%')) return { ...base, cmp: 'contains', value: un(pat.slice(1, -1)) }
    if (pat.endsWith('%')) return { ...base, cmp: 'starts', value: un(pat.slice(0, -1)) }
    return null
  }
  const o = /^(<>|>=|<=|=|>|<)\s*([\s\S]+)$/.exec(rest)
  if (!o) return null
  const cmp = OPS[o[1]]
  const r = o[2].trim()
  if (/^-?\d+(\.\d+)?$/.test(r)) return { ...base, cmp, value: r }
  const q = /^'((?:[^']|'')*)'$/.exec(r)
  if (q) return { ...base, cmp, value: q[1].replace(/''/g, "'") }
  if (/^\w+$/.test(r) && known.has(r)) return { ...base, cmp, rhsField: r }
  return null
}

/**
 * Read a statement written in the builder's own shape back into rows. Returns null when it says more than the builder
 * can (other columns, ORDER BY, mixed AND/OR, functions), so the SQL is left exactly as typed.
 */
export function parseSql(sql: string, known: Map<string, unknown>): { conds: Condition[]; join: Join } | null {
  const m = STATEMENT.exec(sql)
  if (!m) return null
  if (!m[1]) return { conds: [emptyCondition()], join: 'AND' }
  const { parts, join } = splitTop(m[1])
  if (join === 'MIXED') return null
  const conds: Condition[] = []
  for (const part of parts) {
    const c = parsePart(part, known)
    if (!c) return null
    conds.push(c)
  }
  return { conds, join }
}
