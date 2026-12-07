<script lang="ts">
  import Icon from './Icon.svelte'
  import { app, fmtNum } from '../lib/state.svelte'
  import { COMPARISONS, compile, emptyCondition, parseSql, type Condition, type Join } from '../lib/conditions'
  import { untrack } from 'svelte'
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

  let fields = $state<Field[]>([])
  let loadError = $state('')

  // The one query: the builder rows, and the statement they write (which the SQL view edits).
  let conds = $state<Condition[]>([emptyCondition()])
  let join = $state<Join>('AND')
  let sql = $state(builderSql(''))
  /** True while the SQL says more than the builder can show (other columns, ORDER BY, mixed and/or): it stays as typed. */
  let beyond = $state(false)

  const types = $derived(new Map(fields.map((f) => [f.name, f.type])))
  const usable = $derived(fields.filter((f) => f.type !== 'other'))
  const compiled = $derived(compile(conds, join, types))
  // The two sides stay in step. Builder rows write the SQL; typing SQL the builder understands updates the rows.
  $effect(() => {
    const cond = compiled.sql
    untrack(() => {
      const back = parseSql(sql, types)
      if (back && compile(back.conds, back.join, types).sql === cond) return
      const bad = cond && guardExpr(cond)
      sql = builderSql(bad ? '' : cond)
      beyond = false
    })
  })
  function onSql() {
    const back = parseSql(sql, types)
    beyond = !back
    if (!back) return
    if (compile(back.conds, back.join, types).sql !== compiled.sql) {
      conds = back.conds
      join = back.join
    }
  }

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
    onSql()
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
    app.saveSelection({ name: n, sql: sql.trim(), builder: beyond ? undefined : { conds: $state.snapshot(conds), join } })
    naming = false
    name = ''
    msg = { kind: 'ok', text: 'Saved in this browser, and written into the recipe and the methods note.' }
  }
  let savedPick = $state('')
  function load(s: (typeof app.selections)[number]) {
    sql = s.sql
    if (s.builder) {
      conds = $state.snapshot(s.builder.conds) as Condition[]
      join = s.builder.join
    } else onSql()
  }
</script>

<div class="zq">
  <div class="panes">
    <section class="pane" aria-label="Builder">
      <header><span>Builder</span><span class="mute">Where</span></header>
      <div class="conds">
        {#each conds as c, i (i)}
          {@const prob = compiled.problems.find((p) => p.row === i)}
          <div class="crow">
            {#if i > 0}
              <button type="button" class="join" title="Switch between and / or" onclick={() => (join = join === 'AND' ? 'OR' : 'AND')}>{join === 'AND' ? 'and' : 'or'}</button>
            {/if}
            <select class="select sm" aria-label="Field" value={c.field} onchange={(e) => setField(i, e.currentTarget.value)}>
              <option value="">field…</option>
              {#each usable.filter((f) => f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
            </select>
            {#if c.divideBy !== undefined}
              <span class="mute">÷</span>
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
                {#if c.cmp === 'between'}<span class="mute">and</span><input class="input sm val" aria-label="Upper value" bind:value={c.value2} placeholder="number" />{/if}
                {#if types.get(c.field) === 'number' && c.cmp !== 'between'}
                  <button type="button" class="lnk" title="Compare with another field instead of a number" onclick={() => (c.rhsField = usable.find((f) => f.type === 'number' && f.name !== '_zid')?.name ?? '')}>or field</button>
                {/if}
              {/if}
            {/if}
            {#if conds.length > 1}<button type="button" class="x" aria-label="Remove this condition" onclick={() => (conds = conds.filter((_, k) => k !== i))}><Icon name="x" size={11} /></button>{/if}
            {#if prob && (c.field || conds.length > 1)}<span class="bad">{prob.text}</span>{/if}
          </div>
        {/each}
        <button type="button" class="lnk add" onclick={() => (conds = [...conds, emptyCondition()])}>+ Add a condition</button>
      </div>
      {#if beyond}<p class="note">The SQL does more than the builder can show, so the rows are paused. It still runs as written.</p>{/if}
    </section>

    <div class="sync" aria-hidden="true" title="Edit either side; the other follows"><Icon name="swap" size={14} /></div>

    <section class="pane" aria-label="SQL">
      <header>
        <span>SQL</span>
        <span class="tools">
          <select class="select sm" aria-label="Insert a field" value="" onchange={(e) => { const v = e.currentTarget.value; if (v) { field = v; insert(fieldRef(v)) } e.currentTarget.value = '' }}>
            <option value="">+ field</option>
            {#each usable.filter((f) => f.name !== '_zid') as f (f.name)}<option value={f.name}>{f.name}</option>{/each}
          </select>
          <button type="button" class="lnk" disabled={!field || valuesBusy} title={field ? 'List the values of ' + field : 'Insert a field first'} onclick={getValues}>values</button>
        </span>
      </header>
      {#if values}
        <div class="vals" aria-label="Unique values of {field}">
          {#each values as v}<button type="button" class="op" title="{fmtNum(v.n)} zones" onclick={() => insert(literal(v.value))}>{v.value == null ? 'NULL' : String(v.value)}</button>{:else}<span class="mute">No values.</span>{/each}
        </div>
      {/if}
      <textarea id="zq-sql" aria-label="Query" bind:this={ta} bind:value={sql} oninput={onSql} class="code" spellcheck="false" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && run(false)}></textarea>
      <div class="opsrow">
        {#each OPERATORS as o}<button type="button" class="op" title={o.title} onclick={() => insert(o.text)}>{o.label}</button>{/each}
      </div>
      {#if loadError}<p class="note bad">{loadError}</p>{/if}
    </section>
  </div>

  <div class="acts">
    <select class="select sm" aria-label="Selection method" bind:value={mode}>
      {#each MODES as m}<option value={m.id} disabled={m.id !== 'select' && !current?.length}>{m.label}</option>{/each}
    </select>
    <button type="button" class="btn sm primary" disabled={busy} onclick={() => run(true)}>Select zones</button>
    <button type="button" class="btn sm" disabled={busy} onclick={() => run(false)}><Icon name="play" size={12} />Run</button>
    <span class="gap"></span>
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
      {#if savedPick}<button type="button" class="x" aria-label="Delete {savedPick}" onclick={() => { app.removeSelection(savedPick); savedPick = '' }}><Icon name="trash" size={13} /></button>{/if}
    {/if}
    <button type="button" class="btn sm ghost" onclick={() => { conds = [emptyCondition()]; result = null; msg = null; onclear() }}>Clear</button>
    {#if msg}<span class="msg" class:bad={msg.kind === 'bad'} role={msg.kind === 'bad' ? 'alert' : 'status'} title={msg.text}>{msg.text}</span>{/if}
  </div>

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
    gap: 8px;
    padding: 8px 14px 8px;
    overflow: auto;
  }
  .panes {
    display: grid;
    grid-template-columns: minmax(0, 1.1fr) auto minmax(0, 1fr);
    gap: 0 8px;
    align-items: stretch;
  }
  .pane {
    display: flex;
    flex-direction: column;
    gap: 8px;
    min-width: 0;
    border: 1px solid var(--line);
    border-radius: 8px;
    background: var(--bg-2, rgba(127, 127, 127, 0.05));
    padding: 8px 10px 10px;
  }
  .pane header {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 8px;
    min-height: 24px;
    font-size: 12.5px;
    font-weight: 600;
  }
  .sync {
    display: grid;
    place-items: center;
    color: var(--accent);
  }
  .conds {
    display: flex;
    flex-direction: column;
    gap: 6px;
    align-items: flex-start;
  }
  .crow {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 6px;
  }
  .zq :global(select.select) {
    width: auto;
    max-width: 150px;
  }
  .crow :global(.input.val) {
    width: 84px;
  }
  .nm {
    width: 110px;
  }
  .mute {
    color: var(--muted);
    font-weight: 400;
    font-size: 12.5px;
  }
  .join {
    border: 0;
    background: none;
    padding: 0 2px;
    font: inherit;
    font-size: 12.5px;
    font-weight: 600;
    color: var(--accent);
    cursor: pointer;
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
  .tools {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 4px;
    font-weight: 400;
  }
  .vals {
    display: flex;
    gap: 4px;
    flex-wrap: wrap;
    max-height: 48px;
    overflow: auto;
  }
  .op {
    min-width: 24px;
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
    flex: 1;
    min-height: 84px;
    width: 100%;
    resize: vertical;
    border: 0;
    border-radius: 0;
    background: transparent;
    color: inherit;
    font: 13px/1.55 var(--mono, monospace);
    padding: 0;
  }
  .code:focus-visible {
    outline: none;
  }
  .pane:focus-within {
    border-color: var(--accent);
  }
  .note {
    margin: 0;
    font-size: 12px;
    color: var(--muted);
  }
  .acts {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 6px;
  }
  .gap {
    flex: 1;
  }
  .opsrow {
    display: flex;
    flex-wrap: wrap;
    gap: 4px;
  }
  .msg {
    flex: 1 1 100%;
    min-width: 0;
    font-size: 12.5px;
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
    max-height: 220px;
  }
  @media (max-width: 760px) {
    .panes {
      grid-template-columns: 1fr;
    }
    .sync {
      display: none;
    }
  }
</style>
