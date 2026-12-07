<script lang="ts">
  import Icon from './Icon.svelte'
  import { app, fmtNum } from '../lib/state.svelte'
  import { COMPARISONS, compile, emptyCondition, type Condition, type Join } from '../lib/conditions'
  import { MODES, OPERATORS, builderSql, combine, fieldList, fieldRef, guardExpr, guardSql, literal, runStatement, uniqueValues, type Field, type Mode, type QueryResult } from '../lib/select'

  /**
   * One query over the zones, seen two ways. The Builder writes a statement from rows; the SQL view shows that same
   * statement, editable, with fields, operators and values to click. Whatever the statement returns can be looked at
   * as a table (Run), and when it returns `_zid` the zones it returns can be selected on the map (Select zones).
   */
  let {
    current = null,
    onapply,
    onclear,
  }: {
    /** Zones selected now (so "add to", "remove from" and "select from" have something to work on). */
    current?: number[] | null
    onapply: (ids: number[], label: string) => void
    onclear: () => void
  } = $props()

  const DEFAULT_SQL = 'SELECT * EXCLUDE (geom, _zid)\nFROM result\nORDER BY 2 DESC\nLIMIT 20'

  let tab = $state<'builder' | 'sql'>('builder')
  let fields = $state<Field[]>([])
  let loadError = $state('')

  // The one query: the builder rows, and the statement they write (which the SQL view edits).
  let conds = $state<Condition[]>([emptyCondition()])
  let join = $state<Join>('AND')
  let sql = $state(builderSql(''))
  /** True once the statement was typed over: the builder can no longer describe it. */
  let edited = $state(false)

  const types = $derived(new Map(fields.map((f) => [f.name, f.type])))
  const usable = $derived(fields.filter((f) => f.type !== 'other'))
  const compiled = $derived(compile(conds, join, types))
  // The builder writes the statement whenever its rows change.
  $effect(() => {
    const cond = compiled.sql
    const bad = cond && guardExpr(cond)
    sql = builderSql(bad ? '' : cond)
    edited = false
  })

  const cmpsFor = (field: string) => COMPARISONS.filter((c) => c.for.includes(types.get(field) === 'text' ? 'text' : 'number'))
  function setField(i: number, name: string) {
    const c = conds[i]
    c.field = name
    if (!cmpsFor(name).some((x) => x.id === c.cmp)) c.cmp = cmpsFor(name)[0].id
    if (types.get(name) === 'text') c.divideBy = undefined
  }

  $effect(() => {
    // Fields are the result's columns; they change only when a run does.
    void app.resultSig
    fieldList().then((f) => (fields = f.filter((x) => x.name !== 'geom'))).catch((e) => (loadError = String(e?.message ?? e)))
  })

  // SQL view helpers
  let field = $state('')
  let values = $state<{ value: unknown; n: number }[] | null>(null)
  let valuesBusy = $state(false)
  let ta: HTMLTextAreaElement | undefined = $state()
  $effect(() => {
    void field
    values = null
  })
  /** Put text where the cursor is in the statement, replacing any selected text. */
  function insert(text: string) {
    const a = ta?.selectionStart ?? sql.length
    const b = ta?.selectionEnd ?? sql.length
    sql = sql.slice(0, a) + text + sql.slice(b)
    edited = true
    const at = a + (text === '()' ? 1 : text.length)
    requestAnimationFrame(() => {
      ta?.focus()
      ta?.setSelectionRange(at, at)
    })
  }
  async function getValues() {
    if (!field) return
    valuesBusy = true
    try {
      values = await uniqueValues(field)
    } catch (e) {
      msg = { kind: 'bad', text: clean(e) }
    } finally {
      valuesBusy = false
    }
  }

  // Running
  let mode = $state<Mode>('select')
  let result = $state.raw<QueryResult | null>(null)
  let msg = $state<{ kind: 'ok' | 'bad'; text: string } | null>(null)
  let busy = $state(false)
  const clean = (e: unknown) => String((e as Error)?.message ?? e).replace(/^.*?Error: /s, '').split('\n')[0]
  const cell = (v: unknown) => (typeof v === 'number' ? fmtNum(v, 3) : typeof v === 'bigint' ? v.toString() : v == null ? '' : typeof v === 'object' ? JSON.stringify(v) : String(v))

  async function run(select: boolean) {
    msg = null
    busy = true
    try {
      const r = await runStatement(sql)
      result = r
      if (!select) return
      if (r.ids == null) return void (msg = { kind: 'bad', text: 'To select zones on the map the query must return _zid. Add _zid to the list of columns, or use SELECT *.' })
      const next = combine(mode, current ?? [], r.ids)
      onapply(next, `${fmtNum(next.length)} selected`)
      msg = { kind: 'ok', text: `${fmtNum(next.length)} zones selected.` }
    } catch (e) {
      result = null
      msg = { kind: 'bad', text: `That did not run: ${clean(e)}` }
    } finally {
      busy = false
    }
  }

  // Saving
  let naming = $state(false)
  let name = $state('')
  function save() {
    const n = name.trim()
    if (!n || guardSql(sql)) return
    app.saveSelection({ name: n, sql: sql.trim(), builder: edited ? undefined : { conds: $state.snapshot(conds), join } })
    naming = false
    name = ''
    msg = { kind: 'ok', text: 'Saved in this browser, and written into the recipe and the methods note.' }
  }
  let savedPick = $state('')
  function load(s: (typeof app.selections)[number]) {
    if (s.builder) {
      conds = $state.snapshot(s.builder.conds) as Condition[]
      join = s.builder.join
      tab = 'builder'
    } else {
      sql = s.sql
      edited = true
      tab = 'sql'
    }
  }
</script>

<div class="zq">
  <div class="main">
    {#if tab === 'builder'}
      <div class="conds">
        {#each conds as c, i (i)}
          {@const prob = compiled.problems.find((p) => p.row === i)}
          <div class="crow">
            {#if i === 0}
              <span class="lead">Where</span>
            {:else}
              <button type="button" class="lead join" title="Switch between and / or" onclick={() => (join = join === 'AND' ? 'OR' : 'AND')}>{join === 'AND' ? 'and' : 'or'}</button>
            {/if}
            <select class="ink" aria-label="Field" value={c.field} onchange={(e) => setField(i, e.currentTarget.value)}>
              <option value="">field</option>
              {#each usable.filter((f) => f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
            </select>
            {#if c.divideBy !== undefined}
              <span class="mute">÷</span>
              <select class="ink" aria-label="Divided by" bind:value={c.divideBy}>
                {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
              </select>
              <button type="button" class="x" aria-label="Remove the division" onclick={() => (c.divideBy = undefined)}><Icon name="x" size={10} /></button>
            {:else if c.field && types.get(c.field) === 'number'}
              <button type="button" class="lnk" title="Divide by another field, to compare a rate" onclick={() => (c.divideBy = usable.find((f) => f.type === 'number' && f.name !== c.field && f.name !== '_zid')?.name ?? c.field)}>÷ field</button>
            {/if}
            <select class="ink" aria-label="Comparison" bind:value={c.cmp}>
              {#each cmpsFor(c.field) as k}<option value={k.id}>{k.label}</option>{/each}
            </select>
            {#if c.cmp !== 'isnull' && c.cmp !== 'notnull'}
              {#if c.rhsField !== undefined}
                <select class="ink" aria-label="Compare with field" bind:value={c.rhsField}>
                  {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
                </select>
                <button type="button" class="x" aria-label="Use a number instead" onclick={() => (c.rhsField = undefined)}><Icon name="x" size={10} /></button>
              {:else}
                <input class="ink val" aria-label="Value" bind:value={c.value} placeholder={types.get(c.field) === 'text' ? 'text' : 'number'} />
                {#if c.cmp === 'between'}<span class="mute">and</span><input class="ink val" aria-label="Upper value" bind:value={c.value2} placeholder="number" />{/if}
                {#if types.get(c.field) === 'number' && c.cmp !== 'between'}
                  <button type="button" class="lnk" title="Compare with another field instead of a number" onclick={() => (c.rhsField = usable.find((f) => f.type === 'number' && f.name !== '_zid')?.name ?? '')}>or field</button>
                {/if}
              {/if}
            {/if}
            {#if conds.length > 1}<button type="button" class="x" aria-label="Remove this condition" onclick={() => (conds = conds.filter((_, k) => k !== i))}><Icon name="x" size={10} /></button>{/if}
            {#if prob && (c.field || conds.length > 1)}<span class="bad">{prob.text}</span>{/if}
          </div>
        {/each}
        <button type="button" class="lnk add" onclick={() => (conds = [...conds, emptyCondition()])}>+ Add a condition</button>
      </div>
    {:else}
      <div class="sqlv">
        <div class="tools">
          <select class="ink" aria-label="Insert a field" value="" onchange={(e) => { const v = e.currentTarget.value; if (v) { field = v; insert(fieldRef(v)) } e.currentTarget.value = '' }}>
            <option value="">+ field</option>
            {#each usable.filter((f) => f.name !== '_zid') as f (f.name)}<option value={f.name}>{f.name}</option>{/each}
          </select>
          {#each OPERATORS as o}<button type="button" class="op" title={o.title} onclick={() => insert(o.text)}>{o.label}</button>{/each}
          <button type="button" class="lnk" disabled={!field || valuesBusy} title={field ? `List the values of ${field}` : 'Insert a field first'} onclick={getValues}>values{field ? ` of ${field}` : ''}</button>
        </div>
        {#if values}
          <div class="vals" aria-label="Unique values of {field}">
            {#each values as v}<button type="button" class="op" title="{fmtNum(v.n)} zones" onclick={() => insert(literal(v.value))}>{v.value == null ? 'NULL' : String(v.value)}</button>{:else}<span class="mute">No values.</span>{/each}
          </div>
        {/if}
        <textarea id="zq-sql" aria-label="Query" bind:this={ta} bind:value={sql} oninput={() => (edited = true)} class="code" rows="4" spellcheck="false" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && run(false)}></textarea>
        {#if loadError}<span class="bad">{loadError}</span>{/if}
      </div>
    {/if}
  </div>

  <aside class="rail">
    <div class="seg" role="tablist" aria-label="Two views of the same query">
      <button type="button" role="tab" aria-selected={tab === 'builder'} class:on={tab === 'builder'} onclick={() => (tab = 'builder')}>Builder</button>
      <button type="button" role="tab" aria-selected={tab === 'sql'} class:on={tab === 'sql'} title="The same query as SQL. zone_fields is the result plus ACRES (zone area). Ctrl+Enter runs it." onclick={() => (tab = 'sql')}>SQL</button>
    </div>
    <select class="meth" aria-label="Selection method" bind:value={mode}>
      {#each MODES as m}<option value={m.id} disabled={m.id !== 'select' && !current?.length}>{m.label}</option>{/each}
    </select>
    <button type="button" class="go" disabled={busy} onclick={() => run(true)}>Select zones</button>
    <button type="button" class="run" disabled={busy} onclick={() => run(false)}><Icon name="play" size={11} />Run</button>
    <div class="links">
      {#if naming}
        <input class="ink nm" aria-label="Name for this query" placeholder="Name" bind:value={name} onkeydown={(e) => e.key === 'Enter' && save()} />
        <button type="button" class="lnk" disabled={!name.trim()} onclick={save}>Save</button>
      {:else}
        <button type="button" class="lnk" disabled={!sql.trim()} onclick={() => (naming = true)}>Save as…</button>
      {/if}
      <button type="button" class="lnk" onclick={() => { conds = [emptyCondition()]; result = null; msg = null; onclear() }}>Clear</button>
    </div>
    {#if app.selections.length}
      <div class="links">
        <select class="ink" aria-label="Saved queries" bind:value={savedPick} onchange={() => { const q = app.selections.find((x) => x.name === savedPick); if (q) load(q) }}>
          <option value="">Saved queries</option>
          {#each app.selections as q (q.name)}<option value={q.name}>{q.name}</option>{/each}
        </select>
        {#if savedPick}<button type="button" class="x" aria-label="Delete {savedPick}" onclick={() => { app.removeSelection(savedPick); savedPick = '' }}><Icon name="trash" size={12} /></button>{/if}
      </div>
    {/if}
    {#if msg}<p class="msg" class:bad={msg.kind === 'bad'} role={msg.kind === 'bad' ? 'alert' : 'status'}>{msg.text}</p>{/if}
  </aside>

  {#if result}
    <div class="tw scroll res">
      {#if result.rows.length}
        {@const cols = Object.keys(result.rows[0])}
        <table>
          <thead><tr>{#each cols as c}<th>{c}</th>{/each}</tr></thead>
          <tbody>
            {#each result.rows.slice(0, 500) as row}
              <tr>{#each cols as c}<td class:num={typeof row[c] === 'number'}>{cell(row[c])}</td>{/each}</tr>
            {/each}
          </tbody>
        </table>
      {/if}
      <p class="more">{fmtNum(result.rows.length)} rows{result.rows.length > 500 ? ' (showing 500)' : ''} · {result.ms} ms</p>
    </div>
  {/if}
</div>

<style>
  .zq {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 190px;
    gap: 10px 28px;
    padding: 14px 18px 12px;
    overflow: auto;
    align-content: start;
  }
  .main {
    min-width: 0;
  }
  .conds {
    display: flex;
    flex-direction: column;
    gap: 9px;
    align-items: flex-start;
  }
  .crow {
    display: flex;
    align-items: baseline;
    flex-wrap: wrap;
    gap: 4px 10px;
    font-size: 14px;
  }
  .lead {
    min-width: 44px;
    color: var(--muted);
  }
  .join {
    border: 0;
    background: none;
    padding: 0;
    text-align: left;
    font: inherit;
    font-weight: 600;
    color: var(--accent);
    cursor: pointer;
  }
  .mute {
    color: var(--muted);
  }
  /* Controls that read as words in a sentence: no box, a dotted underline says "editable". */
  .ink {
    width: auto;
    max-width: 200px;
    border: 0;
    border-bottom: 1px dotted var(--muted);
    border-radius: 0;
    background: transparent;
    color: inherit;
    font: inherit;
    padding: 0 2px 1px;
    appearance: none;
    cursor: pointer;
  }
  input.ink {
    cursor: text;
    font-family: var(--mono, monospace);
  }
  .ink:hover,
  .ink:focus-visible {
    border-bottom: 1px solid var(--accent);
    outline: none;
  }
  .ink option {
    background: var(--panel, #1b1b1f);
    color: inherit;
  }
  .val {
    width: 84px;
  }
  .nm {
    width: 90px;
  }
  .lnk,
  .x {
    border: 0;
    background: none;
    padding: 0;
    font: inherit;
    font-size: 12.5px;
    color: var(--muted);
    cursor: pointer;
  }
  .lnk:hover:not(:disabled),
  .x:hover {
    color: var(--accent);
  }
  .lnk:disabled {
    opacity: 0.45;
    cursor: default;
  }
  .add {
    margin-left: 54px;
  }
  .sqlv {
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .tools {
    display: flex;
    align-items: baseline;
    flex-wrap: wrap;
    gap: 6px 8px;
    font-size: 13px;
  }
  .vals {
    display: flex;
    gap: 4px;
    flex-wrap: wrap;
    max-height: 50px;
    overflow: auto;
  }
  .op {
    min-width: 26px;
    padding: 1px 6px;
    border: 1px solid var(--line);
    border-radius: 4px;
    background: none;
    color: inherit;
    font: inherit;
    font-size: 12px;
    cursor: pointer;
  }
  .op:hover {
    border-color: var(--accent);
  }
  .code {
    width: 100%;
    resize: vertical;
    border: 0;
    border-left: 2px solid var(--line);
    border-radius: 0;
    background: transparent;
    color: inherit;
    font: 13px/1.5 var(--mono, monospace);
    padding: 2px 0 2px 12px;
  }
  .code:focus-visible {
    outline: none;
    border-left-color: var(--accent);
  }

  .rail {
    display: flex;
    flex-direction: column;
    gap: 8px;
    align-items: stretch;
  }
  .seg {
    display: grid;
    grid-template-columns: 1fr 1fr;
    border-bottom: 1px solid var(--line);
  }
  .seg button {
    border: 0;
    border-bottom: 2px solid transparent;
    margin-bottom: -1px;
    background: none;
    color: var(--muted);
    padding: 2px 0 6px;
    font: inherit;
    font-size: 13px;
    cursor: pointer;
  }
  .seg button.on {
    color: inherit;
    border-bottom-color: var(--accent);
  }
  .meth {
    border: 0;
    border-bottom: 1px dotted var(--muted);
    border-radius: 0;
    background: transparent;
    color: inherit;
    font: inherit;
    font-size: 12.5px;
    padding: 2px 0;
  }
  .meth option {
    background: var(--panel, #1b1b1f);
  }
  .go {
    border: 0;
    border-radius: 6px;
    padding: 9px 12px;
    background: var(--accent);
    color: var(--on-accent, #1a1208);
    font: inherit;
    font-weight: 650;
    cursor: pointer;
  }
  .go:disabled {
    opacity: 0.5;
  }
  .run {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    gap: 6px;
    border: 1px solid var(--line);
    border-radius: 6px;
    padding: 5px 12px;
    background: none;
    color: inherit;
    font: inherit;
    font-size: 13px;
    cursor: pointer;
  }
  .run:hover:not(:disabled) {
    border-color: var(--accent);
  }
  .links {
    display: flex;
    align-items: baseline;
    gap: 14px;
  }
  .msg {
    margin: 0;
    font-size: 12.5px;
    line-height: 1.4;
    color: var(--ok);
  }
  .msg.bad,
  .bad {
    color: var(--bad, #c0392b);
  }
  .bad {
    font-size: 12.5px;
  }
  .res {
    grid-column: 1 / -1;
    max-height: 220px;
  }
  @media (max-width: 760px) {
    .zq {
      grid-template-columns: 1fr;
    }
  }
</style>
