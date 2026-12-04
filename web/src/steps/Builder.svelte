<script lang="ts">
  import { onDestroy, onMount } from 'svelte'
  import Icon from '../components/Icon.svelte'
  import { app, fmtNum } from '../lib/state.svelte'
  import { previewDef, type PreviewResult } from '../lib/pipeline'
  import { acsPath, DEC_PATH, groupVariables, listGroups, type CensusGroup } from '../lib/census'
  import { binValues, buildColumns, buildDef, defaultRules, isComplete, parseTable, type ParsedTable } from '../lib/builder'
  import type { DimRule, ExtraLines, VariableDef, Weight } from '../lib/types'

  const editing = app.editing
  type Ds = 'acs5' | 'dec2020'
  let dataset = $state<Ds>(editing?.dataset === 'dec2020' ? 'dec2020' : 'acs5')
  let groups = $state<Record<Ds, CensusGroup[] | null>>({ acs5: null, dec2020: null })
  let q = $state('')
  let suggestOpen = $state(false)
  let loading = $state(false)
  let err = $state('')

  let table = $state<ParsedTable | null>(null)
  let rules = $state<DimRule[]>([])
  let prefix = $state('')
  let label = $state('')
  let total = $state(false)
  let weight = $state<Weight>('households')
  let names = $state<Record<string, string>>({})
  let shares = $state(!!editing?.shares)
  let moe = $state(!!editing?.moe)
  let extra = $state<ExtraLines[]>([])

  // Manual groups: a value picked (by click or keyboard) waits for a group to move into; drag works too.
  let moving = $state<{ dim: number; value: string } | null>(null)
  let dropTarget = $state<string | null>(null)

  // "Add column" editor
  let adding = $state<{ index: number | null; name: string; label: string; lines: string[]; q: string } | null>(null)

  const OFTEN: Record<Ds, [string, string][]> = {
    acs5: [
      ['B01001', 'Sex by age'],
      ['B08201', 'Household size by vehicles'],
      ['B19001', 'Household income'],
      ['B25044', 'Tenure by vehicles'],
      ['B08301', 'Means of transportation to work'],
      ['B25024', 'Units in structure'],
      ['B25034', 'Year structure built'],
      ['B23025', 'Employment status'],
    ],
    dec2020: [
      ['P12', 'Sex by age'],
      ['H9', 'Household size'],
      ['H4', 'Tenure'],
      ['P5', 'Hispanic or Latino by race'],
      ['P16', 'Household type'],
    ],
  }

  const path = (d: Ds) => (d === 'acs5' ? acsPath(app.year) : DEC_PATH)

  async function ensureGroups(d: Ds) {
    if (groups[d]) return
    try {
      const g = await listGroups(path(d))
      groups = { ...groups, [d]: g.filter((x) => /^[A-Z]+\d/.test(x.name)) }
    } catch {
      /* typeahead is optional */
    }
  }

  const suggestions = $derived.by(() => {
    const list = groups[dataset]
    const s = q.trim().toLowerCase()
    if (!list || !s) return []
    const words = s.split(/\s+/)
    return list
      .filter((g) => g.name.toLowerCase().startsWith(s) || words.every((w) => g.description.toLowerCase().includes(w)))
      .sort((a, b) => Number(!a.name.toLowerCase().startsWith(s)) - Number(!b.name.toLowerCase().startsWith(s)) || a.name.length - b.name.length || a.name.localeCompare(b.name))
      .slice(0, 12)
  })

  const niceConcept = (c: string) => c.replace(/\s*\(in \d{4} inflation-adjusted dollars\)/i, '').replace(/^[A-Z\s,()-]+$/, (m) => m.charAt(0) + m.slice(1).toLowerCase())

  async function load(id: string, from?: VariableDef | null) {
    const name = id.trim().toUpperCase()
    if (!name) return
    loading = true
    err = ''
    suggestOpen = false
    try {
      const vars = await groupVariables(path(dataset), name)
      if (!vars.length) throw new Error(`${name} has no estimate lines in this dataset.`)
      const t = parseTable(name, vars, niceConcept(vars[0]?.concept ?? ''))
      table = t
      q = name
      const r = from?.recipe
      if (r && r.table === name && r.rules.length === t.dims.length) {
        rules = r.rules.map((x) => ({ ...x }))
        prefix = r.prefix
        total = !!r.total
        names = { ...(r.names ?? {}) }
        extra = (r.extra ?? []).map((x) => ({ ...x, lines: [...x.lines] }))
        weight = r.weight ?? from!.weight
        label = from!.label
        shares = !!(r.shares ?? from!.shares)
        moe = !!(r.moe ?? from!.moe)
      } else {
        rules = defaultRules(t)
        names = {}
        extra = []
        total = false
        prefix = from ? (from.columns[0]?.name.split('_')[0] ?? name) : name
        label = from?.label ?? t.concept
        weight = from?.weight ?? 'households'
      }
    } catch (e) {
      err = String((e as Error)?.message ?? e)
      table = null
    } finally {
      loading = false
    }
  }

  onMount(() => {
    ensureGroups(dataset)
    if (editing && (editing.dataset === 'acs5' || editing.dataset === 'dec2020')) load(editing.table, editing)
  })

  function switchDataset(d: Ds) {
    if (d === dataset) return
    dataset = d
    table = null
    q = ''
    ensureGroups(d)
  }

  function setMode(i: number, mode: DimRule['mode']) {
    const d = table!.dims[i]
    if (mode === 'manual') {
      // Start from the current grouping when there is one, so switching to manual keeps what was set up.
      const prev = rules[i]
      const groups =
        prev.mode === 'breaks' && d.bounds
          ? binValues(d, prev.breaks ?? []).bins.map((b) => ({ name: b.label, values: [...b.values] }))
          : prev.mode === 'keep'
            ? d.values.map((v) => ({ name: v || 'None', values: [v] }))
            : [{ name: 'Group 1', values: [...d.values] }]
      rules[i] = { mode, groups }
      return
    }
    rules[i] = mode === 'pick' ? { mode, pick: [...d.values] } : mode === 'breaks' ? { mode, breaks: rules[i].breaks ?? [] } : { mode }
  }

  function moveValue(i: number, v: string, to: number) {
    const gs = (rules[i].groups ?? []).map((g) => ({ ...g, values: g.values.filter((x) => x !== v) }))
    if (to >= 0 && gs[to]) gs[to].values.push(v)
    rules[i] = { ...rules[i], groups: gs }
  }
  function addGroup(i: number) {
    const gs = rules[i].groups ?? []
    rules[i] = { ...rules[i], groups: [...gs, { name: `Group ${gs.length + 1}`, values: [] }] }
  }
  function renameGroup(i: number, k: number, name: string) {
    rules[i] = { ...rules[i], groups: (rules[i].groups ?? []).map((g, j) => (j === k ? { ...g, name } : g)) }
  }
  function removeGroup(i: number, k: number) {
    rules[i] = { ...rules[i], groups: (rules[i].groups ?? []).filter((_, j) => j !== k) }
  }
  const groupOf = (r: DimRule, v: string) => (r.groups ?? []).findIndex((g) => g.values.includes(v))

  function toggleBreak(i: number, lb: number) {
    const cur = rules[i].breaks ?? []
    rules[i] = { ...rules[i], breaks: cur.includes(lb) ? cur.filter((b) => b !== lb) : [...cur, lb].sort((a, b) => a - b) }
  }

  function togglePick(i: number, v: string) {
    const cur = rules[i].pick ?? []
    rules[i] = { ...rules[i], pick: cur.includes(v) ? cur.filter((x) => x !== v) : [...cur, v] }
  }

  const recipe = $derived(
    table
      ? { dataset, table: table.table, rules, prefix, total, names, weight: dataset === 'acs5' ? weight : undefined, shares, moe: dataset === 'acs5' && moe, extra }
      : null,
  )
  const generated = $derived(table && recipe ? buildColumns(table, { ...recipe, names: {} }) : [])
  /** Index where hand-added columns start in the output list. */
  const extraStart = $derived(table && recipe ? buildColumns(table, { ...recipe, extra: [] }).length : 0)

  // ---- Add column
  const leafLabel = (path: string[]) => path.filter(Boolean).join(' · ') || 'Total'
  const leafOptions = $derived.by(() => {
    if (!table || !adding) return []
    const words = adding.q.trim().toLowerCase().split(/\s+/).filter(Boolean)
    return table.leaves.filter((l) => words.every((w) => `${l.v} ${leafLabel(l.path)}`.toLowerCase().includes(w)))
  })
  function startAdd(index: number | null = null) {
    const x = index == null ? null : extra[index]
    adding = { index, name: x?.name ?? `${prefix || table?.table}_X${extra.length + 1}`, label: x?.label ?? '', lines: [...(x?.lines ?? [])], q: '' }
  }
  function saveAdd() {
    if (!adding || !adding.lines.length) return
    const x = { name: adding.name.trim().toUpperCase().replace(/[^A-Z0-9_]/g, '_'), label: adding.label.trim() || adding.name, lines: adding.lines }
    extra = adding.index == null ? [...extra, x] : extra.map((e, i) => (i === adding!.index ? x : e))
    adding = null
  }
  function toggleLine(v: string) {
    if (!adding) return
    adding.lines = adding.lines.includes(v) ? adding.lines.filter((x) => x !== v) : [...adding.lines, v]
  }

  const columns = $derived(table && recipe ? buildColumns(table, recipe) : [])
  const complete = $derived(table ? isComplete(table, rules) : false)
  const usedLeaves = $derived(new Set(columns.flatMap((c) => c.terms.map((t) => t.v))))
  const dupNames = $derived(columns.map((c) => c.name).filter((n, i, a) => a.indexOf(n) !== i))
  const clash = $derived.by(() => {
    const others = app.chosen.filter((d) => d.id !== (editing?.id ?? '')).flatMap((d) => d.columns.map((c) => c.name))
    return columns.map((c) => c.name).filter((n) => others.includes(n))
  })
  // Colour index per value, alternating per bin, so bins read as groups.
  function binIndex(i: number): Map<string, number> {
    const m = new Map<string, number>()
    const d = table!.dims[i]
    if (rules[i].mode !== 'breaks' || !d.bounds) return m
    binValues(d, rules[i].breaks ?? []).bins.forEach((b, k) => b.values.forEach((v) => m.set(v, k)))
    return m
  }

  function save() {
    if (!table || !recipe) return
    const def = buildDef(table, $state.snapshot(recipe) as typeof recipe, label.trim() || table.concept)
    app.saveCustom(def)
    // Editing a catalog row replaces it in the selection with the customised copy.
    if (editing && !editing.custom && editing.id !== def.id) app.toggle(editing.id, false)
    if (editing?.custom && editing.id !== def.id) app.removeCustom(editing.id)
    app.toast('ok', `${def.label}: ${def.columns.length} columns added to My variables.`)
    app.editing = null
    app.step = 'variables'
  }

  function cancel() {
    app.editing = null
    app.step = 'variables'
  }

  // ---- Preview: the three most populous zones, computed like a run (debounced)
  let preview = $state<PreviewResult | null>(null)
  let previewBusy = $state(false)
  let previewErr = $state('')
  let previewTimer: ReturnType<typeof setTimeout> | undefined
  let previewSeq = 0
  const previewSig = $derived(table ? JSON.stringify([dataset, table.table, weight, app.options.allocation, app.year, columns.map((c) => [c.name, c.terms])]) : '')
  $effect(() => {
    const sig = previewSig
    clearTimeout(previewTimer)
    if (!sig || !table || !columns.length || !app.hasKey || !app.zones) return
    previewTimer = setTimeout(async () => {
      const seq = ++previewSeq
      previewBusy = true
      previewErr = ''
      try {
        const def = { id: 'preview', label, group: '', dataset, table: table!.table, weight: dataset === 'acs5' ? weight : 'population', columns: $state.snapshot(columns) } as VariableDef
        const res = await previewDef({
          def,
          lines: [...table!.leaves.map((l) => l.v), ...(table!.total ? [table!.total] : [])],
          key: app.key.trim(),
          geoKey: app.geoKey,
          bbox: app.zones!.bbox,
          year: app.year,
          idField: app.idField,
          allocation: app.options.allocation,
        })
        if (seq === previewSeq) preview = res
      } catch (e) {
        if (seq === previewSeq) previewErr = String((e as Error)?.message ?? e)
      } finally {
        if (seq === previewSeq) previewBusy = false
      }
    }, 600)
  })
  onDestroy(() => clearTimeout(previewTimer))
</script>

<div class="wrap">
  <main class="scroll">
    <div class="inner">
      <nav class="crumb"><button type="button" onclick={cancel}>Variables</button><Icon name="chev" size={14} /><span>{editing ? `Edit ${editing.label}` : 'New custom variable'}</span></nav>
      <div class="sec">
        <h1>Build your own variable</h1>
        <p class="lead">Pick any table. Its dimensions are read from the Census labels, so the same controls work for age, vehicles, tenure, commute mode or anything else.</p>
      </div>

      <div class="pick">
        <div class="seg" role="group" aria-label="Dataset">
          <button type="button" aria-pressed={dataset === 'acs5'} onclick={() => switchDataset('acs5')}>ACS 5-year</button>
          <button type="button" aria-pressed={dataset === 'dec2020'} onclick={() => switchDataset('dec2020')}>Decennial 2020</button>
          <button type="button" disabled title="LEHD downloads need a relay; planned">LODES</button>
          <button type="button" disabled title="Needs a CTPP key; planned">CTPP</button>
        </div>
        <div class="tsearch">
          <label class="search">
            <Icon name="search" size={15} />
            <input
              placeholder={dataset === 'acs5' ? 'Table id or words, e.g. B25044 or tenure vehicles' : 'Table id or words, e.g. P12 or sex by age'}
              bind:value={q}
              onfocus={() => (suggestOpen = true)}
              oninput={() => (suggestOpen = true)}
              onkeydown={(e) => e.key === 'Enter' && load(suggestions[0]?.name ?? q)}
            />
            {#if loading}<span class="spin"></span>{:else if table}<span class="mono meta">{table.leaves.length} cells · {dataset === 'acs5' ? 'block group' : 'block'}</span>{/if}
          </label>
          {#if suggestOpen && suggestions.length}
            <ul class="sugg card" role="listbox">
              {#each suggestions as g}
                <li><button type="button" onmousedown={(e) => { e.preventDefault(); load(g.name) }}><span class="mono">{g.name}</span><span>{niceConcept(g.description)}</span></button></li>
              {/each}
            </ul>
          {/if}
        </div>
      </div>
      <div class="often">
        <span>Often used:</span>
        {#each OFTEN[dataset] as [id, name]}
          <button type="button" class:on={table?.table === id} onclick={() => load(id)}><span class="mono">{id}</span>{name}</button>
        {/each}
      </div>
      {#if err}<div class="alert bad"><Icon name="alert" />{err}</div>{/if}

      {#if table}
        <section class="dims">
          <div class="sh"><h2>Dimensions</h2><span>read from the table's labels{#if table.marginals.length} · {table.marginals.length} subtotal lines skipped{/if}</span></div>
          {#each table.dims as d, i (i)}
            {@const r = rules[i]}
            {@const bins = binIndex(i)}
            {@const mis = r.mode === 'breaks' && d.bounds ? binValues(d, r.breaks ?? []).misaligned : []}
            <div class="dim card">
              <div class="dh">
                <span class="dt">{d.title}<small>{d.values.length} values{d.bounds ? ' · ordered' : ''}</small></span>
                <div class="seg" role="group" aria-label="How to use {d.title}">
                  <button type="button" aria-pressed={r.mode === 'combine'} onclick={() => setMode(i, 'combine')}>Combine</button>
                  <button type="button" aria-pressed={r.mode === 'keep'} onclick={() => setMode(i, 'keep')}>Keep each</button>
                  {#if d.bounds}<button type="button" aria-pressed={r.mode === 'breaks'} onclick={() => setMode(i, 'breaks')}>Breakpoints</button>{/if}
                  <button type="button" aria-pressed={r.mode === 'pick'} onclick={() => setMode(i, 'pick')}>Pick</button>
                  <button type="button" aria-pressed={r.mode === 'manual'} onclick={() => setMode(i, 'manual')}>Manual</button>
                </div>
              </div>
              {#if r.mode === 'breaks'}
                <p class="hint">Click a value to start a new group there.</p>
                <div class="vals">
                  {#each d.values as v, k}
                    {@const lb = d.bounds?.[k]}
                    {@const isBreak = lb != null && (r.breaks ?? []).includes(lb)}
                    <button type="button" class="val" class:brk={isBreak} data-bin={(bins.get(v) ?? 0) % 2} disabled={lb == null || !Number.isFinite(lb) || k === 0} onclick={() => lb != null && toggleBreak(i, lb)}>
                      {#if isBreak}<span class="cut"></span>{/if}{v || '(none)'}
                    </button>
                  {/each}
                </div>
                {#if mis.length}<div class="alert warn"><Icon name="alert" />Break {mis.join(', ')} falls inside a Census category; that category stays in the lower group.</div>{/if}
              {:else if r.mode === 'manual'}
                {@const gs = r.groups ?? []}
                {@const left = d.values.filter((v) => groupOf(r, v) < 0)}
                <p class="hint">Drag values between groups, or click a value and then <b>Move here</b>. Values left out are not counted.</p>
                <div class="mboard">
                  {#each [...gs.map((g, k) => ({ k, g })), { k: -1, g: { name: 'Left out', values: left } }] as { k, g } (k)}
                    {@const tid = `${i}:${k}`}
                    <div
                      class="mcol"
                      class:out={k < 0}
                      class:over={dropTarget === tid}
                      data-bin={k < 0 ? '' : k % 2}
                      role="group"
                      aria-label={k < 0 ? 'Left out' : `Group ${g.name}`}
                      ondragover={(e) => { e.preventDefault(); dropTarget = tid }}
                      ondragleave={() => dropTarget === tid && (dropTarget = null)}
                      ondrop={(e) => {
                        e.preventDefault()
                        const v = e.dataTransfer?.getData('text/plain')
                        dropTarget = null
                        if (v != null && d.values.includes(v)) moveValue(i, v, k)
                        moving = null
                      }}
                    >
                      <div class="mgh">
                        {#if k < 0}
                          <span class="mlo">Left out</span>
                        {:else}
                          <input class="input sm" value={g.name} aria-label="Group name" onchange={(e) => renameGroup(i, k, e.currentTarget.value)} />
                        {/if}
                        <span class="mono n">{g.values.length}</span>
                        {#if k >= 0}<button class="mini" type="button" aria-label="Remove group {g.name}" onclick={() => removeGroup(i, k)}><Icon name="x" size={13} /></button>{/if}
                      </div>
                      {#if moving && moving.dim === i && groupOf(r, moving.value) !== k}
                        <button class="btn sm movehere" type="button" onclick={() => { moveValue(i, moving!.value, k); moving = null }}>Move “{moving.value}” here</button>
                      {/if}
                      <div class="chips">
                        {#each g.values as v (v)}
                          <button
                            type="button"
                            class="chip"
                            draggable="true"
                            aria-pressed={moving?.dim === i && moving.value === v}
                            ondragstart={(e) => { e.dataTransfer?.setData('text/plain', v); moving = null }}
                            onclick={() => (moving = moving?.dim === i && moving.value === v ? null : { dim: i, value: v })}
                          >{v || '(none)'}</button>
                        {/each}
                        {#if !g.values.length}<span class="empty-col">Drop values here</span>{/if}
                      </div>
                    </div>
                  {/each}
                  <button class="btn sm ghost addg" type="button" onclick={() => addGroup(i)}><Icon name="plus" size={13} />Add group</button>
                </div>
              {:else if r.mode === 'pick'}
                <div class="vals">
                  {#each d.values as v}
                    <label class="val pickv" class:off={!(r.pick ?? []).includes(v)}><input class="check" type="checkbox" checked={(r.pick ?? []).includes(v)} onchange={() => togglePick(i, v)} />{v || '(none)'}</label>
                  {/each}
                </div>
              {:else}
                <div class="vals static">
                  {#each d.values as v}<span class="val" class:dim-off={r.mode === 'combine'}>{v || '(none)'}</span>{/each}
                </div>
              {/if}
            </div>
          {/each}
          <p class="fine">Combine sums a dimension away. Keep writes a column per value. Breakpoints group ordered values. Pick keeps only the values you tick, summed. Manual lets you name groups and assign each value.</p>
        </section>

        <section class="out card">
          <div class="oh"><h2>Output columns · {columns.length}</h2><button class="btn sm ghost" type="button" onclick={() => startAdd()}><Icon name="plus" size={13} />Add column</button></div>
          <div class="ol scroll">
            {#each columns as c, k (k)}
              {@const gen = generated[k]?.name ?? c.name}
              {@const xi = k - extraStart}
              <div class="orow" class:added={xi >= 0}>
                {#if xi >= 0}
                  <input
                    class="input sm mono"
                    class:bad={dupNames.includes(c.name) || clash.includes(c.name)}
                    value={c.name}
                    aria-label="Column name for {c.label}"
                    onchange={(e) => (extra = extra.map((x, j) => (j === xi ? { ...x, name: e.currentTarget.value.trim().toUpperCase().replace(/[^A-Z0-9_]/g, '_') } : x)))}
                  />
                  <span class="ol-l">{c.label}<span class="badge">added</span></span>
                  <span class="ol-x">
                    <span class="mono ol-t" title={c.terms.map((t) => t.v).join(' + ')}>{c.terms.length} line{c.terms.length > 1 ? 's' : ''}</span>
                    <button class="mini" type="button" aria-label="Edit {c.name}" onclick={() => startAdd(xi)}><Icon name="edit" size={13} /></button>
                    <button class="mini" type="button" aria-label="Remove {c.name}" onclick={() => (extra = extra.filter((_, j) => j !== xi))}><Icon name="trash" size={13} /></button>
                  </span>
                {:else}
                <input
                  class="input sm mono"
                  class:bad={dupNames.includes(c.name) || clash.includes(c.name)}
                  value={c.name}
                  aria-label="Column name for {c.label}"
                  onchange={(e) => {
                    const v = e.currentTarget.value.trim().toUpperCase().replace(/[^A-Z0-9_]/g, '_')
                    names = v && v !== gen ? { ...names, [gen]: v } : Object.fromEntries(Object.entries(names).filter(([key]) => key !== gen))
                  }}
                />
                <span class="ol-l">{c.label}</span>
                <span class="mono ol-t" title={c.terms.map((t) => t.v).join(' + ')}>{c.terms.length} line{c.terms.length > 1 ? 's' : ''}</span>
                {/if}
              </div>
            {/each}
          </div>
          {#if adding}
            <div class="adder">
              <div class="adh">
                <label class="fld">Column name<input class="input sm mono" bind:value={adding.name} /></label>
                <label class="fld grow">Label<input class="input sm" bind:value={adding.label} placeholder="e.g. Under $25,000" /></label>
              </div>
              <label class="search sm">
                <Icon name="search" size={14} />
                <input placeholder="Filter lines" bind:value={adding.q} aria-label="Filter table lines" />
                <span class="mono meta">{adding.lines.length} picked</span>
              </label>
              <div class="lines scroll">
                {#each leafOptions as l (l.v)}
                  <label class="line"><input class="check" type="checkbox" checked={adding.lines.includes(l.v)} onchange={() => toggleLine(l.v)} /><span>{leafLabel(l.path)}</span><span class="mono">{l.v}</span></label>
                {/each}
              </div>
              <div class="ada">
                <button class="btn sm ghost" type="button" onclick={() => (adding = null)}>Cancel</button>
                <button class="btn sm primary" type="button" disabled={!adding.lines.length || !adding.name.trim()} onclick={saveAdd}>{adding.index == null ? 'Add column' : 'Save column'}</button>
              </div>
            </div>
          {/if}
          <div class="ofoot">
            {#if extra.length}
              <span class="warn"><Icon name="info" size={15} /></span><span>Added columns reuse lines from the others, so the parts-add-up check is off for this variable.</span>
            {:else if complete && !total}
              <span class="ok"><Icon name="check" size={15} /></span><span>Every line is used once. Columns add up to <span class="mono">{table.total}</span>, and the run checks it per zone.</span>
            {:else if !complete}
              <span class="warn"><Icon name="info" size={15} /></span><span>{usedLeaves.size} of {table.leaves.length} lines used: some values are left out, so columns are a subset of the total.</span>
            {:else}
              <span class="ok"><Icon name="check" size={15} /></span><span>Every line is used once, plus the table total.</span>
            {/if}
          </div>
          {#if dupNames.length}<div class="alert bad"><Icon name="alert" />Repeated names: {[...new Set(dupNames)].join(', ')}</div>{/if}
          {#if clash.length}<div class="alert warn"><Icon name="alert" />Already used by another selected variable: {clash.join(', ')}</div>{/if}
        </section>

        <section class="out card prev">
          <div class="oh">
            <h2>Preview · {preview?.zones.length || 3} zones</h2>
            <span class="pmeta">{#if previewBusy}<span class="spin"></span>{/if}{preview?.source ?? ''}</span>
          </div>
          {#if !app.hasKey}
            <p class="pnote">Add a Census key on Year & sources to preview real values for your zones.</p>
          {:else if previewErr}
            <div class="alert bad"><Icon name="alert" />{previewErr}</div>
          {:else if preview && preview.zones.length}
            <div class="tw scroll">
              <table>
                <thead><tr><th>{app.idField}</th>{#each columns as c}<th class="num">{c.name}</th>{/each}</tr></thead>
                <tbody>
                  {#each preview.zones as z (z.zid)}
                    <tr><td class="mono">{z.id}</td>{#each columns as _, i}<td class="num">{fmtNum(z.values[i] ?? 0)}</td>{/each}</tr>
                  {/each}
                </tbody>
              </table>
            </div>
            <p class="pnote">The three most populous zones, allocated the way the run will do it. Only their counties are fetched.</p>
          {:else}
            <p class="pnote">{previewBusy ? 'Fetching the table for these zones…' : 'Waiting for the zones’ blocks…'}</p>
          {/if}
        </section>
      {:else if !loading && !err}
        <div class="placeholder card">
          <Icon name="sliders" size={22} />
          <span>Search for a table or pick one above. Any ACS or Decennial table works.</span>
        </div>
      {/if}
    </div>
  </main>

  <aside>
    <div class="body scroll">
      <label class="fld">Name in your catalog<input class="input" bind:value={label} placeholder="e.g. Population by age" /></label>
      <label class="fld">Column prefix<input class="input mono" bind:value={prefix} oninput={() => (names = {})} /></label>
      {#if dataset === 'acs5'}
        <label class="fld">
          Split block groups to blocks by
          <select class="select" bind:value={weight}>
            <option value="households">Households · Decennial 2020</option>
            <option value="population">Population · Decennial 2020</option>
            <option value="housing">Housing units · Decennial 2020</option>
            <option value="area">Land area</option>
          </select>
          <small>Use population for person tables (age, poverty, race); households for household tables.</small>
        </label>
      {:else}
        <div class="fld">Allocation<small>Decennial tables are read at block level, so they are counted exactly; no split needed.</small></div>
      {/if}
      <div class="tog">
        <button type="button" class="switch" role="switch" aria-checked={total} aria-label="Also write the table total" onclick={() => (total = !total)}><span></span></button>
        <span>Also write the table total<small class="mono">{prefix || 'PREFIX'}_TOT</small></span>
      </div>
      <div class="fld">
        Write
        <div class="writes">
          <label><input class="check" type="checkbox" checked disabled />Counts</label>
          <label><input class="check" type="checkbox" bind:checked={shares} />Shares of the table total<small class="mono">_SH</small></label>
          <label class:dis={dataset !== 'acs5'}><input class="check" type="checkbox" bind:checked={moe} disabled={dataset !== 'acs5'} />Margins of error<small class="mono">_M · ACS only</small></label>
        </div>
      </div>
      <p class="fine">Saved variables live in this browser and travel inside recipe.json, so a colleague who opens your recipe gets them too.</p>
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={cancel}>Cancel</button>
      <button class="btn primary" type="button" disabled={!table || !columns.length || dupNames.length > 0} onclick={save}><Icon name="plus" size={15} />{editing ? 'Save' : 'Add'} {columns.length} columns</button>
    </div>
  </aside>
</div>

<style>
  .mboard {
    display: flex;
    flex-wrap: wrap;
    gap: 10px;
    align-items: flex-start;
  }
  .mcol {
    flex: 1 1 200px;
    max-width: 320px;
    display: flex;
    flex-direction: column;
    gap: 8px;
    padding: 8px;
    border: 1px solid var(--line2);
    border-radius: 10px;
    transition: border-color 0.1s, background 0.1s;
  }
  .mcol[data-bin='1'] {
    background: var(--accent-soft);
  }
  .mcol.out {
    border-style: dashed;
    opacity: 0.85;
  }
  .mcol.over {
    border-color: var(--accent);
    box-shadow: 0 0 0 1px var(--accent);
  }
  .mlo {
    flex: 1;
    font-size: 12.5px;
    color: var(--muted2);
    padding-left: 4px;
  }
  .chips {
    display: flex;
    flex-wrap: wrap;
    gap: 5px;
    min-height: 26px;
  }
  .chip {
    padding: 4px 9px;
    border: 1px solid var(--line3);
    border-radius: 7px;
    background: var(--card);
    color: var(--text);
    font-size: 12px;
    cursor: grab;
  }
  .chip[aria-pressed='true'] {
    border-color: var(--accent);
    color: var(--accent);
  }
  .empty-col {
    font-size: 11.5px;
    color: var(--faint);
    padding: 4px;
  }
  .movehere {
    border-style: dashed;
  }
  .addg {
    align-self: center;
  }
  .orow.added {
    grid-template-columns: 180px minmax(0, 1fr) auto;
  }
  .ol-x {
    display: flex;
    align-items: center;
    gap: 4px;
  }
  .ol-x .ol-t {
    margin-right: 6px;
  }
  .orow.added .ol-l {
    display: flex;
    gap: 6px;
    align-items: center;
  }
  .adder {
    display: flex;
    flex-direction: column;
    gap: 8px;
    padding: 12px 16px;
    border-top: 1px solid var(--line);
    background: var(--bg);
  }
  .adh {
    display: flex;
    gap: 10px;
  }
  .adh .grow {
    flex: 1;
  }
  .lines {
    max-height: 220px;
    border: 1px solid var(--line);
    border-radius: 8px;
  }
  .line {
    display: flex;
    align-items: center;
    gap: 8px;
    padding: 6px 10px;
    border-bottom: 1px solid var(--line);
    font-size: 12.5px;
    cursor: pointer;
  }
  .line span:nth-of-type(1) {
    flex: 1;
  }
  .line .mono {
    font-size: 11px;
    color: var(--faint);
  }
  .ada {
    display: flex;
    justify-content: flex-end;
    gap: 8px;
  }
  .prev table {
    width: 100%;
    border-collapse: collapse;
    font-size: 12.5px;
  }
  .prev th,
  .prev td {
    padding: 7px 12px;
    border-bottom: 1px solid var(--line);
    text-align: left;
    white-space: nowrap;
  }
  .prev th {
    font-family: var(--mono);
    font-size: 11px;
    font-weight: 500;
    color: var(--muted2);
  }
  .prev .num {
    text-align: right;
    font-variant-numeric: tabular-nums;
  }
  .pmeta {
    display: flex;
    gap: 8px;
    align-items: center;
    font-size: 12px;
    color: var(--faint);
  }
  .pnote {
    margin: 0;
    padding: 10px 16px 14px;
    font-size: 12.5px;
    color: var(--muted2);
  }
  .mgh {
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .mgh .input {
    width: 150px;
  }
  .mgh .n {
    font-size: 11px;
    color: var(--faint);
  }
  .writes {
    display: flex;
    flex-direction: column;
    gap: 8px;
    color: var(--text);
    font-size: 13px;
  }
  .writes label {
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .writes small {
    margin-left: auto;
    color: var(--faint);
    font-size: 11px;
  }
  .writes .dis {
    opacity: 0.5;
  }
  .wrap {
    flex: 1;
    display: flex;
    min-width: 0;
    min-height: 0;
  }
  @media (max-width: 960px) {
    .wrap {
      flex-wrap: wrap;
      overflow: auto;
    }
  }
  main {
    flex: 999 1 560px;
    min-width: 0;
    background: var(--canvas);
  }
  .inner {
    max-width: 900px;
    margin: 0 auto;
    padding: 22px 32px 48px;
    display: flex;
    flex-direction: column;
    gap: 18px;
  }
  .crumb {
    display: flex;
    align-items: center;
    gap: 6px;
    font-size: 13px;
    color: var(--muted2);
  }
  .crumb button {
    border: 0;
    padding: 0;
    background: none;
    color: var(--link);
  }
  .sec {
    display: flex;
    flex-direction: column;
    gap: 4px;
  }
  h1 {
    margin: 0;
    font-size: 22px;
    font-weight: 600;
    letter-spacing: -0.02em;
  }
  h2 {
    margin: 0;
    font-size: 14px;
    font-weight: 600;
  }
  .lead {
    margin: 0;
    font-size: 13.5px;
    color: var(--muted2);
    line-height: 1.5;
  }
  .pick {
    display: flex;
    flex-wrap: wrap;
    gap: 10px;
    align-items: center;
  }
  .tsearch {
    position: relative;
    flex: 1 1 320px;
  }
  .search {
    display: flex;
    align-items: center;
    gap: 8px;
    height: 38px;
    padding: 0 12px;
    border: 1px solid var(--line3);
    border-radius: 9px;
    background: var(--card);
    color: var(--faint);
  }
  .search:focus-within {
    border-color: var(--accent);
  }
  .search input {
    flex: 1;
    min-width: 0;
    border: 0;
    outline: none;
    background: transparent;
    color: var(--text);
    font-size: 13.5px;
  }
  .meta {
    font-size: 11.5px;
    white-space: nowrap;
  }
  .sugg {
    position: absolute;
    z-index: 5;
    left: 0;
    right: 0;
    top: 42px;
    list-style: none;
    margin: 0;
    padding: 4px;
    box-shadow: var(--shadow);
    max-height: 340px;
    overflow: auto;
  }
  .sugg button {
    width: 100%;
    display: flex;
    gap: 12px;
    padding: 8px 10px;
    border: 0;
    border-radius: 8px;
    background: transparent;
    text-align: left;
    font-size: 13px;
  }
  .sugg button:hover {
    background: var(--raised);
  }
  .sugg .mono {
    width: 64px;
    flex: none;
    color: var(--link);
  }
  .often {
    display: flex;
    flex-wrap: wrap;
    gap: 6px;
    align-items: center;
    font-size: 12.5px;
    color: var(--faint);
  }
  .often button {
    display: inline-flex;
    gap: 6px;
    align-items: center;
    height: 28px;
    padding: 0 10px;
    border: 1px solid var(--line3);
    border-radius: 999px;
    background: transparent;
    color: var(--muted);
    font-size: 12.5px;
  }
  .often button .mono {
    color: var(--link);
    font-size: 11.5px;
  }
  .often button.on {
    border-color: var(--accent);
    background: var(--accent-soft);
  }
  .dims {
    display: flex;
    flex-direction: column;
    gap: 10px;
  }
  .sh {
    display: flex;
    align-items: baseline;
    gap: 10px;
    font-size: 12.5px;
    color: var(--faint);
  }
  .dim {
    padding: 14px 16px;
    display: flex;
    flex-direction: column;
    gap: 10px;
  }
  .dh {
    display: flex;
    flex-wrap: wrap;
    gap: 10px;
    align-items: center;
    justify-content: space-between;
  }
  .dt {
    display: flex;
    align-items: baseline;
    gap: 8px;
    font-weight: 600;
    font-size: 13.5px;
  }
  .dt small {
    font-weight: 400;
    font-size: 12px;
    color: var(--faint);
  }
  .hint {
    margin: 0;
    font-size: 12px;
    color: var(--faint);
  }
  .vals {
    display: flex;
    flex-wrap: wrap;
    gap: 5px;
  }
  .val {
    position: relative;
    display: inline-flex;
    align-items: center;
    gap: 6px;
    height: 28px;
    padding: 0 10px;
    border: 1px solid var(--line2);
    border-radius: 7px;
    background: var(--raised);
    color: var(--text2);
    font-size: 12px;
  }
  button.val:disabled {
    opacity: 1;
    cursor: default;
  }
  .val[data-bin='1'] {
    background: var(--accent-soft);
    border-color: color-mix(in srgb, var(--accent) 30%, var(--line2));
  }
  .val.brk {
    border-left: 3px solid var(--accent);
  }
  .val.dim-off {
    opacity: 0.55;
  }
  .pickv {
    cursor: pointer;
  }
  .pickv.off {
    opacity: 0.5;
  }
  .fine {
    margin: 0;
    font-size: 12.5px;
    color: var(--faint);
    line-height: 1.5;
  }
  .out {
    display: flex;
    flex-direction: column;
    overflow: hidden;
  }
  .oh {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 10px;
    padding: 12px 16px;
    border-bottom: 1px solid var(--line);
  }
  .ol {
    max-height: 420px;
  }
  .orow {
    display: grid;
    grid-template-columns: 180px minmax(0, 1fr) 70px;
    gap: 12px;
    align-items: center;
    padding: 6px 16px;
    border-bottom: 1px solid var(--line);
    font-size: 13px;
  }
  .orow .input.bad {
    border-color: var(--bad);
  }
  .ol-l {
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .ol-t {
    font-size: 11.5px;
    color: var(--faint);
    text-align: right;
  }
  .ofoot {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    padding: 12px 16px;
    font-size: 13px;
    color: var(--muted);
  }
  .out .alert {
    margin: 0 16px 12px;
  }
  .ok {
    color: var(--ok);
  }
  .warn {
    color: var(--warn);
  }
  .placeholder {
    display: flex;
    flex-direction: column;
    align-items: center;
    gap: 10px;
    padding: 48px;
    color: var(--faint);
    text-align: center;
    border-style: dashed;
  }
  .spin {
    width: 14px;
    height: 14px;
    border: 2px solid var(--line3);
    border-top-color: var(--accent);
    border-radius: 50%;
    animation: spin 0.8s linear infinite;
  }
  @keyframes spin {
    to {
      transform: rotate(360deg);
    }
  }
  aside {
    flex: 1 1 320px;
    max-width: 380px;
    display: flex;
    flex-direction: column;
    border-left: 1px solid var(--line);
    background: var(--panel);
    min-height: 0;
  }
  .body {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 18px;
    padding: 20px 22px;
    min-height: 0;
  }
  .fld {
    display: flex;
    flex-direction: column;
    gap: 6px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .fld small {
    font-size: 12px;
    color: var(--faint);
    line-height: 1.45;
  }
  .tog {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    font-size: 13px;
  }
  .tog > span {
    display: flex;
    flex-direction: column;
    gap: 2px;
  }
  .tog small {
    font-size: 11.5px;
    color: var(--faint);
  }
  .footer {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 22px;
    border-top: 1px solid var(--line);
  }
</style>
