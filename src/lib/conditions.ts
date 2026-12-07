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
