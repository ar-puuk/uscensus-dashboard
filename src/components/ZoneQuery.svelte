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
  <div class="bar">
    <div class="seg" role="tablist" aria-label="Two views of the same query">
      <button type="button" role="tab" aria-selected={tab === 'builder'} class:on={tab === 'builder'} onclick={() => (tab = 'builder')}>Builder</button>
      <button type="button" role="tab" aria-selected={tab === 'sql'} class:on={tab === 'sql'} title="The same query as SQL. zone_fields is the result plus ACRES (zone area). Ctrl+Enter runs it." onclick={() => (tab = 'sql')}>SQL</button>
    </div>
    <button type="button" class="btn sm" disabled={busy} onclick={() => run(false)}><Icon name="play" size={12} />Run</button>
    <span class="grp">
      <select class="select sm" aria-label="Selection method" bind:value={mode}>
        {#each MODES as m}<option value={m.id} disabled={m.id !== 'select' && !current?.length}>{m.label}</option>{/each}
      </select>
      <button type="button" class="btn sm primary" disabled={busy} onclick={() => run(true)}>Select zones</button>
    </span>
    <button type="button" class="btn sm ghost" onclick={() => { conds = [emptyCondition()]; result = null; msg = null; onclear() }}>Clear</button>
    {#if naming}
      <input class="input sm nm" aria-label="Name for this query" placeholder="Name" bind:value={name} onkeydown={(e) => e.key === 'Enter' && save()} />
      <button type="button" class="btn sm" disabled={!name.trim()} onclick={save}>Save</button>
    {:else}
      <button type="button" class="btn sm ghost" disabled={!sql.trim()} onclick={() => (naming = true)}>Save as…</button>
    {/if}
    {#if app.selections.length}
      <select class="select sm" aria-label="Saved queries" bind:value={savedPick} onchange={() => { const q = app.selections.find((x) => x.name === savedPick); if (q) load(q) }}>
        <option value="">Saved…</option>
        {#each app.selections as q (q.name)}<option value={q.name}>{q.name}</option>{/each}
      </select>
      {#if savedPick}<button type="button" class="btn sm ghost" aria-label="Delete {savedPick}" onclick={() => { app.removeSelection(savedPick); savedPick = '' }}><Icon name="trash" size={13} /></button>{/if}
    {/if}
    {#if msg}<span class="msg" class:bad={msg.kind === 'bad'} role={msg.kind === 'bad' ? 'alert' : 'status'} title={msg.text}>{msg.text}</span>{/if}
  </div>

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
          <select class="select sm" aria-label="Field" value={c.field} onchange={(e) => setField(i, e.currentTarget.value)}>
            <option value="">field…</option>
            {#each usable.filter((f) => f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
          </select>
          {#if c.divideBy !== undefined}
            <span class="fine">÷</span>
            <select class="select sm" aria-label="Divided by" bind:value={c.divideBy}>
              {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
            </select>
            <button type="button" class="x" aria-label="Remove the division" onclick={() => (c.divideBy = undefined)}><Icon name="x" size={11} /></button>
          {:else if c.field && types.get(c.field) === 'number'}
            <button type="button" class="lnk" title="Divide by another field, to compare a rate" onclick={() => (c.divideBy = usable.find((f) => f.type === 'number' && f.name !== c.field && f.name !== '_zid')?.name ?? c.field)}>÷ field</button>
          {/if}
          <select class="select sm" aria-label="Comparison" bind:value={c.cmp}>
            {#each cmpsFor(c.field) as k}<option value={k.id}>{k.label}</option>{/each}
          </select>
          {#if c.cmp !== 'isnull' && c.cmp !== 'notnull'}
            {#if c.rhsField !== undefined}
              <select class="select sm" aria-label="Compare with field" bind:value={c.rhsField}>
                {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
              </select>
              <button type="button" class="x" aria-label="Use a number instead" onclick={() => (c.rhsField = undefined)}><Icon name="x" size={11} /></button>
            {:else}
              <input class="input sm val" aria-label="Value" bind:value={c.value} placeholder={types.get(c.field) === 'text' ? 'text' : 'number'} />
              {#if c.cmp === 'between'}<span class="fine">and</span><input class="input sm val" aria-label="Upper value" bind:value={c.value2} placeholder="number" />{/if}
              {#if types.get(c.field) === 'number' && c.cmp !== 'between'}
                <button type="button" class="lnk" title="Compare with another field instead of a number" onclick={() => (c.rhsField = usable.find((f) => f.type === 'number' && f.name !== '_zid')?.name ?? '')}>or field</button>
              {/if}
            {/if}
          {/if}
          {#if conds.length > 1}<button type="button" class="x" aria-label="Remove this condition" onclick={() => (conds = conds.filter((_, k) => k !== i))}><Icon name="x" size={11} /></button>{/if}
          {#if i === conds.length - 1}<button type="button" class="lnk" onclick={() => (conds = [...conds, emptyCondition()])}>+ condition</button>{/if}
          {#if prob && (c.field || conds.length > 1)}<span class="fine bad">{prob.text}</span>{/if}
        </div>
      {/each}
    </div>
  {:else}
    <div class="sqlv">
      <div class="tools">
        <select class="select sm" aria-label="Insert a field" value="" onchange={(e) => { const v = e.currentTarget.value; if (v) { field = v; insert(fieldRef(v)) } e.currentTarget.value = '' }}>
          <option value="">Insert field…</option>
          {#each usable.filter((f) => f.name !== '_zid') as f (f.name)}<option value={f.name}>{f.name}</option>{/each}
        </select>
        {#each OPERATORS as o}<button type="button" class="op" title={o.title} onclick={() => insert(o.text)}>{o.label}</button>{/each}
        <span class="sp"></span>
        <select class="select sm" aria-label="Field to list values of" bind:value={field}>
          <option value="">Values of…</option>
          {#each usable.filter((f) => f.name !== '_zid') as f (f.name)}<option value={f.name}>{f.name}</option>{/each}
        </select>
        <button type="button" class="btn sm" disabled={!field || valuesBusy} onclick={getValues}>List</button>
      </div>
      {#if values}
        <div class="vals" aria-label="Unique values of {field}">
          {#each values as v}<button type="button" class="op" title="{fmtNum(v.n)} zones. Click to add." onclick={() => insert(literal(v.value))}>{v.value == null ? 'NULL' : String(v.value)}</button>{:else}<span class="fine">No values.</span>{/each}
        </div>
      {/if}
      <textarea id="zq-sql" aria-label="Query" bind:this={ta} bind:value={sql} oninput={() => (edited = true)} class="input mono" rows="3" spellcheck="false" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && run(false)}></textarea>
      {#if loadError}<span class="fine bad">{loadError}</span>{/if}
    </div>
  {/if}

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
    display: flex;
    flex-direction: column;
    gap: 6px;
    padding: 6px 12px 8px;
    overflow: auto;
  }
  .bar,
  .crow,
  .tools,
  .grp {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 6px;
  }
  .grp {
    gap: 0;
  }
  .grp :global(select) {
    border-top-right-radius: 0;
    border-bottom-right-radius: 0;
  }
  .grp :global(.btn) {
    border-top-left-radius: 0;
    border-bottom-left-radius: 0;
  }
  .seg {
    display: inline-flex;
    border: 1px solid var(--line);
    border-radius: 6px;
    overflow: hidden;
  }
  .seg button {
    border: 0;
    background: none;
    color: var(--muted);
    padding: 3px 12px;
    font-size: 12.5px;
  }
  .seg button.on {
    background: var(--hover, rgba(127, 127, 127, 0.2));
    color: inherit;
    font-weight: 600;
  }
  .zq :global(select.select) {
    width: auto;
    max-width: 170px;
  }
  .nm {
    width: 120px;
  }
  .conds {
    display: flex;
    flex-direction: column;
    gap: 4px;
  }
  .lead {
    width: 40px;
    font-size: 12.5px;
    color: var(--muted);
    text-align: right;
  }
  .join {
    border: 0;
    background: none;
    cursor: pointer;
    font-weight: 600;
    color: var(--link);
  }
  .crow :global(.input.val) {
    width: 90px;
  }
  .lnk,
  .x {
    border: 0;
    background: none;
    color: var(--muted);
    font-size: 12px;
    padding: 2px 4px;
    cursor: pointer;
  }
  .lnk:hover,
  .x:hover {
    color: var(--link);
  }
  .sqlv {
    display: flex;
    flex-direction: column;
    gap: 6px;
  }
  .sp {
    flex: 1;
  }
  .vals {
    display: flex;
    gap: 4px;
    flex-wrap: wrap;
    max-height: 52px;
    overflow: auto;
  }
  .op {
    min-width: 28px;
    padding: 2px 7px;
    border: 1px solid var(--line);
    border-radius: 5px;
    background: none;
    color: inherit;
    font-size: 12px;
  }
  .op:hover {
    border-color: var(--link);
  }
  .zq textarea.input {
    width: 100%;
    max-width: none;
    resize: vertical;
  }
  .msg {
    flex: 1;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    font-size: 12.5px;
    color: var(--ok);
  }
  .msg.bad,
  .bad {
    color: var(--bad, #c0392b);
  }
  .fine {
    margin: 0;
    font-size: 12px;
    color: var(--muted);
  }
  .res {
    max-height: 220px;
  }
</style>
