<script lang="ts">
  import Icon from './Icon.svelte'
  import { app, fmtNum } from '../lib/state.svelte'
  import { COMPARISONS, compile, emptyCondition, parseSql, type Condition, type Join } from '../lib/conditions'
  import { untrack } from 'svelte'
  import { MODES, OPERATORS, builderSql, combine, fieldList, fieldRef, guardExpr, guardSql, literal, runStatement, uniqueValues, type Field, type Mode } from '../lib/select'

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

  /** Two views of the one expression, as in desktop GIS: clause rows, or the SQL with its field, operator and value pickers. */
  let view = $state<'clauses' | 'sql'>('clauses')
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
  let msg = $state<{ kind: 'ok' | 'bad'; text: string } | null>(null)
  let busy = $state(false)
  const clean = (e: unknown) => String((e as Error)?.message ?? e).replace(/^.*?Error: /s, '').split('\n')[0]

  /** Run the query. Verify only counts the zones; Apply also selects them, and the map fades every other zone. */
  async function run(apply: boolean) {
    msg = null
    busy = true
    try {
      const r = await runStatement(sql)
      if (r.ids == null) return void (msg = { kind: 'bad', text: 'The query must return _zid to select zones. Use SELECT *, or add _zid to the columns.' })
      const total = fmtNum(app.zoneArea.size)
      if (!apply) return void (msg = { kind: 'ok', text: `Valid. ${fmtNum(r.ids.length)} of ${total} zones match.` })
      const next = combine(mode, current ?? [], r.ids)
      onapply(next, `${fmtNum(next.length)} of ${total} zones`)
      msg = { kind: 'ok', text: `${fmtNum(next.length)} of ${total} zones selected.` }
    } catch (e) {
      msg = { kind: 'bad', text: `Not valid: ${clean(e)}` }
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
  <div class="top">
    <div class="form">
      <label for="zq-mode">Selection type</label>
      <select id="zq-mode" class="select sm" bind:value={mode}>
        {#each MODES as m}<option value={m.id} disabled={m.id !== 'select' && !current?.length}>{m.label}</option>{/each}
      </select>
    </div>
    <div class="seg" role="tablist" aria-label="Two views of the same expression">
      <button type="button" role="tab" aria-selected={view === 'clauses'} class:on={view === 'clauses'} onclick={() => (view = 'clauses')}>Clauses</button>
      <button type="button" role="tab" aria-selected={view === 'sql'} class:on={view === 'sql'} title="The same expression as SQL. zone_fields is the result plus ACRES (zone area)." onclick={() => (view = 'sql')}>SQL</button>
    </div>
  </div>

  <div class="body">
    {#if view === 'clauses'}
      <div class="conds">
        {#each conds as c, i (i)}
          {@const prob = compiled.problems.find((p) => p.row === i)}
          <div class="crow">
            {#if i === 0}
              <span class="lead">Where</span>
            {:else}
              <select class="select sm lead" aria-label="Combine with the clause above" value={join} onchange={(e) => (join = e.currentTarget.value as Join)}>
                <option value="AND">And</option>
                <option value="OR">Or</option>
              </select>
            {/if}
            <select class="select sm f" aria-label="Field" value={c.field} onchange={(e) => setField(i, e.currentTarget.value)}>
              <option value="">Field</option>
              {#each usable.filter((f) => f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
            </select>
            {#if c.divideBy !== undefined}
              <span class="op-sign">÷</span>
              <select class="select sm f" aria-label="Divided by" bind:value={c.divideBy}>
                {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
              </select>
              <button type="button" class="x" aria-label="Remove the division" title="Remove the division" onclick={() => (c.divideBy = undefined)}><Icon name="x" size={12} /></button>
            {:else if c.field && types.get(c.field) === 'number'}
              <button type="button" class="chip" title="Divide by another field, to compare a rate" onclick={() => (c.divideBy = usable.find((f) => f.type === 'number' && f.name !== c.field && f.name !== '_zid')?.name ?? c.field)}>÷ field</button>
            {/if}
            <select class="select sm" aria-label="Comparison" bind:value={c.cmp}>
              {#each cmpsFor(c.field) as k}<option value={k.id}>{k.label}</option>{/each}
            </select>
            {#if c.cmp !== 'isnull' && c.cmp !== 'notnull'}
              {#if c.rhsField !== undefined}
                <select class="select sm f" aria-label="Compare with field" bind:value={c.rhsField}>
                  {#each usable.filter((f) => f.type === 'number' && f.name !== '_zid') as f}<option value={f.name}>{f.name}</option>{/each}
                </select>
                <button type="button" class="x" aria-label="Use a number instead" title="Use a number instead" onclick={() => (c.rhsField = undefined)}><Icon name="x" size={12} /></button>
              {:else}
                <input class="input sm val" aria-label="Value" bind:value={c.value} placeholder={types.get(c.field) === 'text' ? 'Text' : 'Number'} />
                {#if c.cmp === 'between'}<span class="op-sign">and</span><input class="input sm val" aria-label="Upper value" bind:value={c.value2} placeholder="Number" />{/if}
                {#if types.get(c.field) === 'number' && c.cmp !== 'between'}
                  <button type="button" class="chip" title="Compare with another field instead of a number" onclick={() => (c.rhsField = usable.find((f) => f.type === 'number' && f.name !== '_zid')?.name ?? '')}>field</button>
                {/if}
              {/if}
            {/if}
            <span class="grow"></span>
            {#if conds.length > 1}<button type="button" class="x" aria-label="Remove this clause" title="Remove this clause" onclick={() => (conds = conds.filter((_, k) => k !== i))}><Icon name="trash" size={13} /></button>{/if}
            {#if prob && (c.field || conds.length > 1)}<span class="bad full">{prob.text}</span>{/if}
          </div>
        {/each}
        <button type="button" class="add" onclick={() => (conds = [...conds, emptyCondition()])}><Icon name="plus" size={13} />Add clause</button>
        {#if beyond}<p class="note">The SQL does more than clauses can show, so they are paused. It still runs as written.</p>{/if}
      </div>
    {:else}
      <div class="classic">
        <div class="col">
          <div class="ch">Fields</div>
          <ul class="list" role="listbox" aria-label="Fields">
            {#each usable.filter((f) => f.name !== '_zid') as f (f.name)}
              <li><button type="button" role="option" aria-selected={field === f.name} class:cur={field === f.name} title="Click to choose, double-click to add to the expression" onclick={() => (field = f.name)} ondblclick={() => insert(fieldRef(f.name))}><span>{f.name}</span><i>{f.type === 'number' ? '123' : 'abc'}</i></button></li>
            {/each}
          </ul>
        </div>
        <div class="col mid">
          <div class="ops">
            {#each OPERATORS as o}<button type="button" class="op" title={o.title} onclick={() => insert(o.text)}>{o.label}</button>{/each}
          </div>
          <textarea id="zq-sql" aria-label="Query" bind:this={ta} bind:value={sql} oninput={onSql} class="code" spellcheck="false" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && run(true)}></textarea>
          {#if beyond}<p class="note">Clauses are paused: this SQL does more than they can show.</p>{/if}
          {#if loadError}<p class="note bad">{loadError}</p>{/if}
        </div>
        <div class="col">
          <div class="ch">Values{field ? ` of ${field}` : ''}<button type="button" class="chip" disabled={!field || valuesBusy} onclick={getValues}>Get unique</button></div>
          <ul class="list" aria-label="Unique values of {field}">
            {#if values}
              {#each values as v}<li><button type="button" title="Click to add to the expression" onclick={() => insert(literal(v.value))}><span>{v.value == null ? 'NULL' : String(v.value)}</span><i>{fmtNum(v.n)}</i></button></li>{:else}<li class="empty">No values</li>{/each}
            {:else}
              <li class="empty">{field ? 'Choose Get unique' : 'Choose a field first'}</li>
            {/if}
          </ul>
        </div>
      </div>
    {/if}
  </div>

  <footer>
    <span class="msg" class:bad={msg?.kind === 'bad'} role={msg?.kind === 'bad' ? 'alert' : 'status'}>{msg?.text ?? ''}</span>
    {#if app.selections.length}
      <select class="select sm saved" aria-label="Saved queries" bind:value={savedPick} onchange={() => { const q = app.selections.find((x) => x.name === savedPick); if (q) load(q) }}>
        <option value="">Saved queries</option>
        {#each app.selections as q (q.name)}<option value={q.name}>{q.name}</option>{/each}
      </select>
      {#if savedPick}<button type="button" class="x" aria-label="Delete {savedPick}" onclick={() => { app.removeSelection(savedPick); savedPick = '' }}><Icon name="trash" size={13} /></button>{/if}
    {/if}
    {#if naming}
      <input class="input sm nm" aria-label="Name for this query" placeholder="Name" bind:value={name} onkeydown={(e) => e.key === 'Enter' && save()} />
      <button type="button" class="btn sm" disabled={!name.trim()} onclick={save}>Save</button>
    {:else}
      <button type="button" class="btn sm ghost" disabled={!sql.trim()} onclick={() => (naming = true)}>Save…</button>
    {/if}
    <button type="button" class="btn sm ghost" onclick={() => { conds = [emptyCondition()]; msg = null; onclear() }}>Clear</button>
    <button type="button" class="btn sm" disabled={busy} onclick={() => run(false)}>Verify</button>
    <button type="button" class="btn sm primary" disabled={busy} onclick={() => run(true)}>Apply</button>
  </footer>
</div>

<style>
  .zq {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .top {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 12px;
    padding: 8px 16px;
  }
  .form {
    display: flex;
    align-items: center;
    gap: 10px;
  }
  .form label {
    font-size: 12.5px;
    color: var(--muted);
  }
  .seg {
    display: inline-flex;
    padding: 2px;
    border: 1px solid var(--line);
    border-radius: 7px;
    background: var(--bg, transparent);
  }
  .seg button {
    border: 0;
    border-radius: 5px;
    background: none;
    color: var(--muted);
    padding: 2px 14px;
    font: inherit;
    font-size: 12.5px;
    cursor: pointer;
  }
  .seg button.on {
    background: var(--accent-soft2, rgba(255, 154, 77, 0.18));
    color: var(--accent);
    font-weight: 600;
  }
  .body {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 2px 16px 8px;
  }
  .conds {
    display: flex;
    flex-direction: column;
    gap: 8px;
    align-items: stretch;
  }
  .crow {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 8px;
  }
  .lead {
    width: 62px;
    flex: none;
    font-size: 12.5px;
    color: var(--muted);
  }
  select.lead {
    color: var(--accent);
    font-weight: 600;
  }
  .zq :global(select.select) {
    width: auto;
    max-width: 190px;
  }
  .zq :global(select.select.f) {
    min-width: 130px;
  }
  .zq :global(.input.val) {
    width: 100px;
  }
  .op-sign {
    color: var(--muted);
    font-size: 12.5px;
  }
  .grow {
    flex: 1;
  }
  .full {
    flex-basis: 100%;
    padding-left: 70px;
  }
  .chip,
  .add {
    display: inline-flex;
    align-items: center;
    gap: 4px;
    border: 1px dashed var(--line);
    border-radius: 6px;
    background: none;
    color: var(--muted);
    padding: 2px 8px;
    font: inherit;
    font-size: 12px;
    cursor: pointer;
  }
  .add {
    align-self: flex-start;
    margin-left: 70px;
  }
  .chip:hover:not(:disabled),
  .add:hover {
    color: var(--accent);
    border-color: var(--accent);
  }
  .chip:disabled {
    opacity: 0.45;
    cursor: default;
  }
  .x {
    display: inline-grid;
    place-items: center;
    width: 24px;
    height: 24px;
    border: 0;
    border-radius: 5px;
    background: none;
    color: var(--muted);
    cursor: pointer;
  }
  .x:hover {
    color: var(--accent);
    background: var(--accent-soft, rgba(255, 154, 77, 0.1));
  }
  .note {
    margin: 0;
    font-size: 12px;
    color: var(--muted);
  }
  .classic {
    display: grid;
    grid-template-columns: minmax(150px, 1fr) minmax(260px, 2.2fr) minmax(150px, 1fr);
    gap: 12px;
    height: 100%;
    min-height: 140px;
  }
  .col {
    display: flex;
    flex-direction: column;
    gap: 6px;
    min-width: 0;
    min-height: 0;
  }
  .ch {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 6px;
    min-height: 22px;
    font-size: 12px;
    color: var(--muted);
  }
  .list {
    flex: 1;
    min-height: 0;
    margin: 0;
    padding: 2px;
    list-style: none;
    overflow: auto;
    border: 1px solid var(--line);
    border-radius: 7px;
  }
  .list button {
    display: flex;
    justify-content: space-between;
    gap: 8px;
    width: 100%;
    border: 0;
    border-radius: 4px;
    background: none;
    color: inherit;
    padding: 3px 8px;
    font: inherit;
    font-size: 12.5px;
    text-align: left;
    cursor: pointer;
  }
  .list button:hover {
    background: var(--accent-soft, rgba(127, 127, 127, 0.12));
  }
  .list button.cur {
    background: var(--accent-soft2, rgba(127, 127, 127, 0.2));
    color: var(--accent);
    font-weight: 600;
  }
  .list i {
    font-style: normal;
    font-size: 11px;
    color: var(--muted);
  }
  .empty {
    padding: 6px 8px;
    font-size: 12px;
    color: var(--muted);
  }
  .ops {
    display: flex;
    flex-wrap: wrap;
    gap: 4px;
  }
  .op {
    min-width: 30px;
    padding: 2px 8px;
    border: 1px solid var(--line);
    border-radius: 5px;
    background: none;
    color: inherit;
    font: inherit;
    font-size: 12px;
    cursor: pointer;
  }
  .op:hover {
    border-color: var(--accent);
    color: var(--accent);
  }
  .code {
    flex: 1;
    min-height: 64px;
    width: 100%;
    resize: none;
    border: 1px solid var(--line);
    border-radius: 7px;
    background: transparent;
    color: inherit;
    font: 13px/1.55 var(--mono, monospace);
    padding: 6px 10px;
  }
  .code:focus-visible {
    outline: none;
    border-color: var(--accent);
  }
  footer {
    display: flex;
    align-items: center;
    gap: 8px;
    padding: 8px 16px;
    border-top: 1px solid var(--line);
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
  .bad {
    font-size: 12.5px;
  }
  .nm {
    width: 120px;
  }
  @media (max-width: 760px) {
    .classic {
      grid-template-columns: 1fr;
    }
  }
</style>
