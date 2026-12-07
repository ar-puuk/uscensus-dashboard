<script lang="ts">
  import Icon from './Icon.svelte'
  import Select from './Select.svelte'
  import { highlight } from '../lib/sqlhl'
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

  const optOf = (names: string[]) => names.map((n) => ({ value: n, label: n }))
  const fieldOpts = $derived([{ value: '', label: 'Choose field' }, ...optOf(usable.filter((f) => f.name !== '_zid').map((f) => f.name))])
  const numOpts = $derived(optOf(usable.filter((f) => f.type === 'number' && f.name !== '_zid').map((f) => f.name)))
  const modeOpts = $derived(MODES.map((m) => ({ value: m.id, label: m.label, disabled: m.id !== 'select' && !current?.length })))
  const joinOpts = [{ value: 'AND', label: 'And' }, { value: 'OR', label: 'Or' }]
  const cmpOpts = (field: string) => cmpsFor(field).map((k) => ({ value: k.id, label: k.label }))
  const savedOpts = $derived([{ value: '', label: 'Saved queries' }, ...app.selections.map((q) => ({ value: q.name, label: q.name }))])
  const fieldSet = $derived(new Set(fields.map((f) => f.name.toUpperCase())))
  const sqlHtml = $derived(highlight(sql, fieldSet))
  const previewHtml = $derived(highlight(compiled.sql ? 'WHERE ' + compiled.sql : 'All zones', fieldSet))
  let pre: HTMLPreElement | undefined = $state()
  /** The coloured copy sits behind the transparent text box; keep it scrolled to the same place. */
  function syncScroll() {
    if (!pre || !ta) return
    pre.scrollTop = ta.scrollTop
    pre.scrollLeft = ta.scrollLeft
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
  /** Clause problems are shown once a run was tried, not while the clause is still being filled in. */
  let tried = $state(false)
  async function run(apply: boolean) {
    msg = null
    tried = true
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
  <div class="tabs">
    <div class="tablist" role="tablist" aria-label="Two views of the same expression">
    <button type="button" role="tab" aria-selected={view === 'clauses'} class:on={view === 'clauses'} onclick={() => (view = 'clauses')}>Builder</button>
    <button type="button" role="tab" aria-selected={view === 'sql'} class:on={view === 'sql'} title="The same expression as SQL. zone_fields is the result plus ACRES (zone area)." onclick={() => (view = 'sql')}>SQL</button>
    </div>
    <div class="method">
      <span>Method</span>
      <Select size="sm" ariaLabel="Method" width="176px" options={modeOpts} bind:value={mode} />
    </div>
  </div>

  <div class="body">
    {#if view === 'clauses'}
      <div class="grid">
        {#each conds as c, i (i)}
          {@const prob = compiled.problems.find((p) => p.row === i)}
          {@const numeric = types.get(c.field) === 'number'}
          {#if i === 0}
            <span class="lab">Where</span>
          {:else}
            <span class="joinc"><Select variant="pill" size="sm" ariaLabel="Combine with the clause above" options={joinOpts} value={join} onchange={(v) => (join = v as Join)} /></span>
          {/if}
          <div class="crow">
            <div class="w-field fcell">
              <Select size="sm" ariaLabel="Field" options={fieldOpts} value={c.field} onchange={(v) => setField(i, String(v))} />
              {#if c.divideBy !== undefined}
                <span class="sign">÷</span>
                <Select size="sm" ariaLabel="Divided by" options={numOpts} bind:value={c.divideBy} />
              {/if}
            </div>
            <Select size="sm" ariaLabel="Comparison" width="164px" options={cmpOpts(c.field)} bind:value={c.cmp} />
            <div class="w-val vcell">
              {#if c.cmp === 'isnull' || c.cmp === 'notnull'}
                <span class="none"></span>
              {:else if c.rhsField !== undefined}
                <Select size="sm" ariaLabel="Compare with field" options={numOpts} bind:value={c.rhsField} />
              {:else if c.cmp === 'between'}
                <input class="input sm" aria-label="Value" bind:value={c.value} placeholder="From" />
                <input class="input sm" aria-label="Upper value" bind:value={c.value2} placeholder="To" />
              {:else}
                <input class="input sm" aria-label="Value" bind:value={c.value} placeholder={types.get(c.field) === 'text' ? 'Text' : 'Number'} />
              {/if}
            </div>
            <button type="button" class="tg" aria-pressed={c.divideBy !== undefined} aria-label="Divide by another field" title="Divide by another field, to compare a rate" disabled={!numeric} onclick={() => (c.divideBy = c.divideBy === undefined ? (usable.find((f) => f.type === 'number' && f.name !== c.field && f.name !== '_zid')?.name ?? c.field) : undefined)}>÷</button>
            <button type="button" class="tg" aria-pressed={c.rhsField !== undefined} aria-label="Compare with a field" title="Compare with another field instead of a value" disabled={!numeric || c.cmp === 'between' || c.cmp === 'isnull' || c.cmp === 'notnull'} onclick={() => (c.rhsField = c.rhsField === undefined ? (usable.find((f) => f.type === 'number' && f.name !== '_zid')?.name ?? '') : undefined)}><Icon name="swap" size={14} /></button>
            <button type="button" class="tg ghost" aria-label="Remove this clause" title="Remove this clause" disabled={conds.length === 1} onclick={() => (conds = conds.filter((_, k) => k !== i))}><Icon name="x" size={14} /></button>
          </div>
          {#if prob && c.field && (tried || c.value)}<span></span><span class="bad">{prob.text}</span>{/if}
        {/each}
        <span></span>
        <div class="addrow">
          <button type="button" class="btn sm ghost" onclick={() => (conds = [...conds, emptyCondition()])}><Icon name="plus" size={14} />Add clause</button>
        </div>
      </div>
      <button type="button" class="preview" title="Show as SQL" onclick={() => (view = 'sql')}>
        <span class="k">SQL</span><code>{#if beyond}Custom SQL. The builder is paused.{:else}{@html previewHtml}{/if}</code>
      </button>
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
          <div class="ch">Expression</div>
          <div class="ops">
            {#each OPERATORS as o}<button type="button" class="op" title={o.title} onclick={() => insert(o.text)}>{o.label}</button>{/each}
          </div>
          <div class="editor">
            <pre class="hl" aria-hidden="true" bind:this={pre}>{@html sqlHtml + '​'}</pre>
            <textarea id="zq-sql" aria-label="Query" bind:this={ta} bind:value={sql} oninput={onSql} onscroll={syncScroll} class="code" spellcheck="false" autocomplete="off" autocapitalize="off" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && run(true)}></textarea>
          </div>
          {#if beyond}<p class="note">The builder is paused: this SQL does more than it can show.</p>{/if}
          {#if loadError}<p class="note bad">{loadError}</p>{/if}
        </div>
        <div class="col">
          <div class="ch"><span>Values{field ? ` of ${field}` : ''}</span><button type="button" class="btn sm ghost" disabled={!field || valuesBusy} onclick={getValues}>Get unique</button></div>
          <ul class="list" aria-label="Unique values of {field}">
            {#if values}
              {#each values as v}<li><button type="button" title="Click to add to the expression" onclick={() => insert(literal(v.value))}><span>{v.value == null ? 'NULL' : String(v.value)}</span><i>{fmtNum(v.n)}</i></button></li>{:else}<li class="empty">No values</li>{/each}
            {:else}
              <li class="empty">{field ? 'Select Get unique' : 'Select a field first'}</li>
            {/if}
          </ul>
        </div>
      </div>
    {/if}
  </div>

  <footer>
    <span class="msg" class:bad={msg?.kind === 'bad'} role={msg?.kind === 'bad' ? 'alert' : 'status'}>{#if msg}<Icon name={msg.kind === 'bad' ? 'alert' : 'check'} size={14} /><span class="mt" title={msg.text}>{msg.text}</span>{/if}</span>
    {#if app.selections.length}
      <Select size="sm" ariaLabel="Saved queries" width="170px" options={savedOpts} bind:value={savedPick} onchange={() => { const q = app.selections.find((x) => x.name === savedPick); if (q) load(q) }} />
      {#if savedPick}<button type="button" class="tg ghost" aria-label="Delete {savedPick}" title="Delete this saved query" onclick={() => { app.removeSelection(savedPick); savedPick = '' }}><Icon name="trash" size={14} /></button>{/if}
    {/if}
    {#if naming}
      <input class="input sm nm" aria-label="Name for this query" placeholder="Query name" bind:value={name} onkeydown={(e) => e.key === 'Enter' && save()} />
      <button type="button" class="btn sm" disabled={!name.trim()} onclick={save}>Save</button>
    {:else}
      <button type="button" class="btn sm ghost" disabled={!sql.trim()} onclick={() => (naming = true)}>Save query</button>
    {/if}
    <button type="button" class="btn sm ghost" onclick={() => { conds = [emptyCondition()]; msg = null; onclear() }}>Clear</button>
    <button type="button" class="btn sm" disabled={busy} onclick={() => run(false)}>Verify</button>
    <button type="button" class="btn sm primary" disabled={busy} title="Apply (Ctrl+Enter in the SQL box)" onclick={() => run(true)}>Apply</button>
  </footer>
</div>

<style>
  /* One 32px control height, one 8px gap, one label column. Everything lines up on these. */
  .zq {
    --h: 32px;
    --gap: 8px;
    --label: 88px;
    --t-kw: #ff9a4d;
    --t-fn: #c3a6ff;
    --t-num: #6fc3ff;
    --t-str: #8ad39a;
    --t-field: #f1f3f6;
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .zq :global(.btn.sm),
  .zq :global(.input.sm) {
    height: var(--h);
  }
  .grid {
    display: grid;
    grid-template-columns: var(--label) minmax(0, 1fr) auto;
    align-items: center;
    gap: var(--gap) 12px;
  }
  :global([data-theme='light']) .zq {
    --t-kw: #c2410c;
    --t-fn: #7a3fd1;
    --t-num: #1d63b8;
    --t-str: #1d7a3a;
    --t-field: #12161c;
  }
  .tabs {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 16px;
    padding: 0 20px;
    border-bottom: 1px solid var(--line2);
  }
  .tablist {
    display: flex;
    gap: 22px;
  }
  .tabs button {
    margin-bottom: -1px;
    padding: 11px 0 9px;
    border: 0;
    border-bottom: 2px solid transparent;
    background: none;
    color: var(--muted);
    font: inherit;
    font-size: 13px;
    font-weight: 500;
    cursor: pointer;
  }
  .tabs button:hover {
    color: var(--text);
  }
  .tabs button.on {
    color: var(--text);
    border-bottom-color: var(--accent);
  }
  .method {
    display: flex;
    align-items: center;
    gap: 10px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .body {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 16px 20px 12px;
  }
  .body .grid {
    grid-template-columns: var(--label) minmax(0, 1fr);
  }
  .lab {
    font-size: 12.5px;
    color: var(--muted);
  }
  .joinc {
    justify-self: start;
  }
  .crow {
    display: flex;
    align-items: center;
    gap: var(--gap);
  }
  .w-field {
    width: 244px;
    flex: none;
  }
  .w-val {
    width: 164px;
    flex: none;
  }
  .fcell,
  .vcell {
    display: flex;
    align-items: center;
    gap: var(--gap);
  }
  .fcell > :global(.sel),
  .vcell > :global(.sel),
  .vcell > :global(input) {
    flex: 1;
    min-width: 0;
    width: 100%;
  }
  .sign {
    color: var(--muted);
    font-size: 13px;
  }
  .none {
    flex: 1;
  }
  .tg {
    display: inline-grid;
    place-items: center;
    flex: none;
    width: var(--h);
    height: var(--h);
    border: 1px solid var(--line3);
    border-radius: 8px;
    background: transparent;
    color: var(--muted);
    font: inherit;
    font-size: 14px;
    cursor: pointer;
  }
  .tg.ghost {
    border-color: transparent;
  }
  .tg:hover:not(:disabled) {
    color: var(--text);
    border-color: var(--line5);
  }
  .tg[aria-pressed='true'] {
    background: var(--accent-soft2, transparent);
    border-color: var(--accent);
    color: var(--accent);
  }
  .tg:disabled {
    opacity: 0.35;
    cursor: default;
  }
  .addrow {
    margin-left: -10px;
  }
  .bad {
    font-size: 12px;
    color: var(--bad, #c0392b);
  }
  .preview {
    display: flex;
    align-items: baseline;
    gap: 10px;
    width: 100%;
    margin-top: 18px;
    padding: 9px 12px;
    border: 1px solid var(--line2);
    border-radius: 8px;
    background: var(--card);
    color: var(--muted);
    text-align: left;
    cursor: pointer;
  }
  .preview:hover {
    border-color: var(--line5);
  }
  .preview .k {
    font-size: 11.5px;
    font-weight: 600;
  }
  .preview code {
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    font: 12.5px var(--mono, ui-monospace, monospace);
    color: var(--text);
  }
  .classic {
    display: grid;
    grid-template-columns: minmax(150px, 1fr) minmax(260px, 2.2fr) minmax(150px, 1fr);
    gap: 16px;
    height: 100%;
    min-height: 150px;
  }
  .col {
    display: flex;
    flex-direction: column;
    gap: var(--gap);
    min-width: 0;
    min-height: 0;
  }
  .ch {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: var(--gap);
    min-height: 24px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .zq .ch :global(.btn.sm) {
    height: 24px;
    padding: 0 8px;
  }
  .list {
    flex: 1;
    min-height: 0;
    margin: 0;
    padding: 4px;
    list-style: none;
    overflow: auto;
    border: 1px solid var(--line3);
    border-radius: 8px;
    background: var(--card);
  }
  .list button span {
    font-family: var(--mono, ui-monospace, monospace);
    font-size: 12px;
  }
  .list button {
    display: flex;
    justify-content: space-between;
    gap: var(--gap);
    width: 100%;
    border: 0;
    border-radius: 5px;
    background: none;
    color: var(--text);
    padding: 4px 8px;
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
    padding: 8px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .ops {
    display: flex;
    flex-wrap: wrap;
    gap: 4px;
  }
  .op {
    font-family: var(--mono, ui-monospace, monospace);
    min-width: 32px;
    height: 24px;
    padding: 0 8px;
    border: 1px solid var(--line3);
    border-radius: 6px;
    background: none;
    color: var(--text);
    font: inherit;
    font-size: 12px;
    cursor: pointer;
  }
  .op:hover {
    border-color: var(--accent);
    color: var(--accent);
  }
  /* Text box over a coloured copy of itself: same box, font and wrapping, so the colours sit exactly under the letters. */
  .editor {
    position: relative;
    flex: 1;
    min-height: 72px;
    border: 1px solid var(--line3);
    border-radius: 8px;
    background: var(--card);
  }
  .editor:focus-within {
    border-color: var(--accent);
    box-shadow: 0 0 0 3px color-mix(in srgb, var(--accent) 18%, transparent);
  }
  .hl,
  .code {
    position: absolute;
    inset: 0;
    margin: 0;
    padding: 10px 12px;
    border: 0;
    font: 13px/1.6 var(--mono, ui-monospace, monospace);
    letter-spacing: 0;
    tab-size: 2;
    white-space: pre-wrap;
    overflow-wrap: break-word;
    word-break: normal;
  }
  .hl {
    overflow: hidden;
    pointer-events: none;
    color: var(--text);
  }
  .code {
    width: 100%;
    height: 100%;
    resize: none;
    overflow: auto;
    background: transparent;
    color: transparent;
    caret-color: var(--text);
    outline: none;
  }
  .code::selection {
    background: color-mix(in srgb, var(--accent) 32%, transparent);
  }
  .hl :global(.t-kw),
  .preview :global(.t-kw) {
    color: var(--t-kw);
    font-weight: 600;
  }
  .hl :global(.t-fn),
  .preview :global(.t-fn) {
    color: var(--t-fn);
  }
  .hl :global(.t-num),
  .preview :global(.t-num) {
    color: var(--t-num);
  }
  .hl :global(.t-str),
  .preview :global(.t-str) {
    color: var(--t-str);
  }
  .hl :global(.t-field),
  .preview :global(.t-field) {
    color: var(--t-field);
  }
  .hl :global(.t-op),
  .preview :global(.t-op) {
    color: var(--muted);
  }
  .hl :global(.t-com),
  .preview :global(.t-com) {
    color: var(--faint);
    font-style: italic;
  }
  .note {
    margin: 0;
    font-size: 12px;
    color: var(--muted);
  }
  footer {
    display: flex;
    align-items: center;
    gap: var(--gap);
    padding: 10px 20px;
    border-top: 1px solid var(--line2);
  }
  .msg {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    flex: 1;
    min-width: 0;
    font-size: 12.5px;
    color: var(--ok);
  }
  .msg :global(svg) {
    flex: none;
  }
  .mt {
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .msg.bad {
    color: var(--bad, #c0392b);
  }
  .nm {
    width: 150px;
  }
  @media (max-width: 760px) {
    .classic {
      grid-template-columns: 1fr;
    }
  }
</style>
