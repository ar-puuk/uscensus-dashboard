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
  <div class="top">
    <div class="tabs" role="tablist" aria-label="Two views of the same query">
      <button type="button" role="tab" aria-selected={tab === 'builder'} class:on={tab === 'builder'} onclick={() => (tab = 'builder')}>Builder</button>
      <button type="button" role="tab" aria-selected={tab === 'sql'} class:on={tab === 'sql'} onclick={() => (tab = 'sql')}>SQL</button>
    </div>
    {#if edited}<span class="fine">The SQL was edited by hand. Changing the builder rewrites it.</span>{/if}
  </div>

  {#if tab === 'builder'}
    <div class="builder">
      <div class="row">
        <span class="fine">Select zones where</span>
        <div class="seg" role="radiogroup" aria-label="Match">
          <button type="button" role="radio" aria-checked={join === 'AND'} class:on={join === 'AND'} onclick={() => (join = 'AND')}>all of these are true</button>
          <button type="button" role="radio" aria-checked={join === 'OR'} class:on={join === 'OR'} onclick={() => (join = 'OR')}>any of these is true</button>
        </div>
      </div>
      {#each conds as c, i (i)}
        {@const prob = compiled.problems.find((p) => p.row === i)}
        <div class="crow">
          <select class="select sm" aria-label="Field" value={c.field} onchange={(e) => setField(i, e.currentTarget.value)}>
            <option value="">Field…</option>
            {#each usable.filter((f) => f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
          </select>
          {#if c.divideBy !== undefined}
            <span class="fine">÷</span>
            <select class="select sm" aria-label="Divided by" bind:value={c.divideBy}>
              {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
            </select>
            <button type="button" class="btn sm ghost" aria-label="Remove the division" onclick={() => (c.divideBy = undefined)}><Icon name="x" size={12} /></button>
          {:else if c.field && types.get(c.field) === 'number'}
            <button type="button" class="btn sm ghost" title="Divide by another field, to compare a rate" onclick={() => (c.divideBy = usable.find((f) => f.type === 'number' && f.name !== c.field && f.name !== '_zid')?.name ?? c.field)}>÷ field</button>
          {/if}
          <select class="select sm" aria-label="Comparison" bind:value={c.cmp}>
            {#each cmpsFor(c.field) as k}<option value={k.id}>{k.label}</option>{/each}
          </select>
          {#if c.cmp !== 'isnull' && c.cmp !== 'notnull'}
            {#if c.rhsField !== undefined}
              <select class="select sm" aria-label="Compare with field" bind:value={c.rhsField}>
                {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
              </select>
              <button type="button" class="btn sm ghost" aria-label="Use a number instead" onclick={() => (c.rhsField = undefined)}><Icon name="x" size={12} /></button>
            {:else}
              <input class="input sm val" aria-label="Value" bind:value={c.value} placeholder={types.get(c.field) === 'text' ? 'text' : 'number'} />
              {#if c.cmp === 'between'}<span class="fine">and</span><input class="input sm val" aria-label="Upper value" bind:value={c.value2} placeholder="number" />{/if}
              {#if types.get(c.field) === 'number' && c.cmp !== 'between'}
                <button type="button" class="btn sm ghost" title="Compare with another field instead of a number" onclick={() => (c.rhsField = usable.find((f) => f.type === 'number' && f.name !== '_zid')?.name ?? '')}>field</button>
              {/if}
            {/if}
          {/if}
          <button type="button" class="btn sm ghost" aria-label="Remove this condition" disabled={conds.length === 1} onclick={() => (conds = conds.filter((_, k) => k !== i))}><Icon name="trash" size={13} /></button>
          {#if prob && (c.field || conds.length > 1)}<span class="fine bad">{prob.text}</span>{/if}
        </div>
      {/each}
      <div class="row">
        <button type="button" class="btn sm" onclick={() => (conds = [...conds, emptyCondition()])}><Icon name="plus" size={12} />Add a condition</button>
        <span class="fine">The SQL view shows the query this writes.</span>
      </div>
    </div>
  {:else}
    <div class="cols">
      <div class="pane">
        <div class="ph">Fields</div>
        <ul class="flist" role="listbox" aria-label="Fields">
          {#each usable.filter((f) => f.name !== '_zid') as f (f.name)}
            <li>
              <button type="button" role="option" aria-selected={field === f.name} class:cur={field === f.name} onclick={() => (field = f.name)} ondblclick={() => insert(fieldRef(f.name))} title="Click to choose, double-click to add to the query">
                <span class="mono">{f.name}</span><span class="ty">{f.type === 'number' ? '123' : 'abc'}</span>
              </button>
            </li>
          {/each}
        </ul>
        {#if loadError}<p class="fine bad">{loadError}</p>{/if}
        <div class="vh">
          <button type="button" class="btn sm" disabled={!field || valuesBusy} onclick={getValues}>Get unique values</button>
          <button type="button" class="btn sm ghost" disabled={!field} onclick={() => insert(fieldRef(field))}>Add field</button>
        </div>
        {#if values}
          <ul class="vlist" aria-label="Unique values of {field}">
            {#each values as v}
              <li><button type="button" onclick={() => insert(literal(v.value))} title="Add to the query"><span class="mono">{v.value == null ? 'NULL' : String(v.value)}</span><span class="ty">{fmtNum(v.n)}</span></button></li>
            {:else}
              <li class="fine">No values.</li>
            {/each}
          </ul>
        {/if}
      </div>
      <div class="pane wide">
        <div class="ops">
          {#each OPERATORS as o}
            <button type="button" class="op" title={o.title} onclick={() => insert(o.text)}>{o.label}</button>
          {/each}
        </div>
        <label class="ph" for="zq-sql">Query</label>
        <textarea id="zq-sql" bind:this={ta} bind:value={sql} oninput={() => (edited = true)} class="input mono" rows="6" spellcheck="false" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && run(false)}></textarea>
        <p class="fine">Ctrl+Enter runs it. DuckDB in this tab. <span class="mono">zone_fields</span> is the result with <span class="mono">ACRES</span> (zone area); other tables: <span class="mono">result, zones, blocks, block_out, acs_wide, dec_wide, zb</span>.</p>
      </div>
    </div>
  {/if}

  <div class="row btns">
    <button type="button" class="btn sm" disabled={busy} onclick={() => run(false)}><Icon name="play" size={12} />Run</button>
    <label class="fine" for="zq-mode">Select zones</label>
    <select id="zq-mode" class="select sm" bind:value={mode}>
      {#each MODES as m}<option value={m.id} disabled={m.id !== 'select' && !current?.length}>{m.label}</option>{/each}
    </select>
    <button type="button" class="btn sm primary" disabled={busy} onclick={() => run(true)}>Select zones</button>
    <button type="button" class="btn sm ghost" onclick={() => { conds = [emptyCondition()]; result = null; msg = null; onclear() }}>Clear</button>
    {#if naming}
      <input class="input sm" aria-label="Name for this query" placeholder="Name" bind:value={name} onkeydown={(e) => e.key === 'Enter' && save()} />
      <button type="button" class="btn sm" disabled={!name.trim()} onclick={save}>Save</button>
    {:else}
      <button type="button" class="btn sm ghost" disabled={!sql.trim()} onclick={() => (naming = true)}>Save as…</button>
    {/if}
  </div>
  {#if msg}<p class="msg" class:bad={msg.kind === 'bad'} role={msg.kind === 'bad' ? 'alert' : 'status'}>{msg.text}</p>{/if}
  {#if app.selections.length}
    <div class="saved">
      <span class="fine">Saved:</span>
      {#each app.selections as s (s.name)}
        <span class="chip">
          <button type="button" class="chipb" title={s.sql} onclick={() => load(s)}>{s.name}</button>
          <button type="button" class="chipx" aria-label="Delete {s.name}" onclick={() => app.removeSelection(s.name)}><Icon name="x" size={11} /></button>
        </span>
      {/each}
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
    gap: 10px;
    padding: 10px 14px 12px;
    overflow: auto;
  }
  .top {
    display: flex;
    align-items: center;
    gap: 14px;
    border-bottom: 1px solid var(--line);
  }
  .tabs {
    display: flex;
    gap: 2px;
  }
  .tabs button {
    border: 0;
    border-bottom: 2px solid transparent;
    background: none;
    color: var(--muted);
    padding: 4px 12px;
    font-size: 13px;
  }
  .tabs button.on {
    color: inherit;
    border-bottom-color: var(--link);
  }
  .builder {
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .crow,
  .row {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 6px;
  }
  .zq :global(select.select),
  .crow :global(.input) {
    width: auto;
    max-width: 190px;
  }
  .crow :global(.input.val) {
    width: 110px;
  }
  .zq textarea.input {
    width: 100%;
    max-width: none;
    resize: vertical;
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
    color: inherit;
    padding: 3px 10px;
    font-size: 12.5px;
  }
  .seg button.on {
    background: var(--hover, rgba(127, 127, 127, 0.2));
    font-weight: 600;
  }
  .cols {
    display: grid;
    grid-template-columns: minmax(190px, 1fr) minmax(300px, 2.4fr);
    gap: 12px;
    align-items: start;
  }
  .pane {
    display: flex;
    flex-direction: column;
    gap: 8px;
    min-width: 0;
  }
  .ph {
    font-size: 11px;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    color: var(--muted);
  }
  ul {
    list-style: none;
    margin: 0;
    padding: 0;
  }
  .flist,
  .vlist {
    max-height: 150px;
    overflow: auto;
    border: 1px solid var(--line);
    border-radius: 6px;
  }
  .flist button,
  .vlist button {
    display: flex;
    justify-content: space-between;
    gap: 8px;
    width: 100%;
    padding: 4px 8px;
    border: 0;
    background: none;
    color: inherit;
    font-size: 12.5px;
    text-align: left;
  }
  .flist button:hover,
  .vlist button:hover {
    background: var(--hover, rgba(127, 127, 127, 0.12));
  }
  .flist button.cur {
    background: var(--hover, rgba(127, 127, 127, 0.18));
    font-weight: 600;
  }
  .ty {
    color: var(--muted);
    font-size: 11px;
  }
  .vh {
    display: flex;
    gap: 6px;
    flex-wrap: wrap;
  }
  .ops {
    display: flex;
    flex-wrap: wrap;
    gap: 4px;
  }
  .op {
    min-width: 36px;
    padding: 4px 8px;
    border: 1px solid var(--line);
    border-radius: 5px;
    background: none;
    color: inherit;
    font-size: 12.5px;
  }
  .op:hover {
    border-color: var(--link);
  }
  .btns input {
    width: 130px;
  }
  .msg {
    margin: 0;
    font-size: 12.5px;
    color: var(--ok);
  }
  .msg.bad,
  .bad {
    color: var(--bad, #c0392b);
  }
  .saved {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px;
  }
  .chip {
    display: inline-flex;
    align-items: center;
    border: 1px solid var(--line);
    border-radius: 999px;
    overflow: hidden;
  }
  .chipb,
  .chipx {
    border: 0;
    background: none;
    color: inherit;
    padding: 2px 8px;
    font-size: 12px;
  }
  .chipx {
    padding: 2px 6px 2px 2px;
    color: var(--muted);
  }
  .fine {
    margin: 0;
    font-size: 12px;
    color: var(--muted);
  }
  .res {
    max-height: 260px;
  }
  @media (max-width: 900px) {
    .cols {
      grid-template-columns: 1fr;
    }
  }
</style>
