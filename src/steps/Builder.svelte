<script lang="ts">
  import { onDestroy, onMount } from 'svelte'
  import Icon from '../components/Icon.svelte'
  import { app, fmtNum } from '../lib/state.svelte'
  import { previewDef, type PreviewResult } from '../lib/pipeline'
  import { acsFor, censusFor } from '../lib/releases'
  import { versionFor, versionKey, versionName, versionsOf, withVersions } from '../lib/versions'
  import { acsPath, decPath, groupVariables, listGroups, type CensusGroup } from '../lib/census'
  import { binValues, buildColumns, defaultRules, isComplete, parseTable, type ParsedTable } from '../lib/builder'
  import type { BuilderRecipe, CensusYearSource, DimRule, ExtraLines, OutColumn, VariableDef, Version, Weight } from '../lib/types'

  type Ds = 'acs5' | 'dec'
  /** One version being edited: its source and years, and the table and lines it was last left with. */
  interface Draft {
    dataset: Ds
    census?: number
    from?: number
    to?: number
    table: string | null
    recipe: BuilderRecipe | null
    columns: OutColumn[]
    weight: Weight
    complete?: boolean
  }
  const editing = app.editing
  const startVersions = editing && (editing.dataset === 'acs5' || editing.dataset === 'dec') ? versionsOf(editing) : []
  let drafts = $state<Draft[]>(
    startVersions.length
      ? startVersions.map((v) => ({ ...v, recipe: v.recipe ?? null }))
      : [{ dataset: 'acs5', table: null, recipe: null, columns: [], weight: 'households' }],
  )
  // Open the version the current year reads.
  const opened = editing && startVersions.length ? versionFor(editing, app.census, app.year, app.plan.acs, app.options.censusYear) : null
  let cur = $state(opened ? Math.max(0, startVersions.findIndex((v) => versionKey(v) === versionKey(opened))) : 0)
  const draft = $derived(drafts[cur])
  const dataset = $derived<Ds>(draft.dataset)
  const decCensus = $derived(draft.census ?? app.census)
  let groups = $state<Record<string, CensusGroup[] | null>>({})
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
  /** This variable's census-year source; 'run' follows Year & sources (only matters with both kinds of version). */
  let inCensusYear = $state<'run' | CensusYearSource>(editing?.inCensusYear ?? 'run')
  label = editing?.label ?? ''
  let extra = $state<ExtraLines[]>([])

  // Lines are moved between output columns by dragging, or by picking one (click / keyboard) and then "Move here".
  let moving = $state<string | null>(null)
  let dropTarget = $state<string | null>(null)

  // "Add column" editor
  let adding = $state<{ index: number | null; name: string; label: string; lines: string[]; q: string } | null>(null)

  const OFTEN: Record<Ds, [string, string][]> = $derived({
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
    dec:
      decCensus >= 2020
        ? [
            ['P12', 'Sex by age'],
            ['H9', 'Household size'],
            ['H4', 'Tenure'],
            ['P5', 'Hispanic or Latino by race'],
            ['P16', 'Household type'],
          ]
        : [
            ['P12', 'Sex by age'],
            ['H13', 'Household size'],
            ['H4', 'Tenure'],
            ['P5', 'Hispanic or Latino by race'],
            ['P18', 'Household type'],
          ],
  })

  /** ACS release whose metadata a version's tables are read from: the last of its range, or the year's release. */
  const acsYearOf = (d: Draft) => Math.min(d.to ?? d.from ?? app.plan.acs ?? app.latestYear, app.latestYear)
  const pathOf = (d: Draft) => (d.dataset === 'acs5' ? acsPath(acsYearOf(d)) : decPath(d.census ?? app.census))
  const path = $derived(pathOf(draft))

  async function ensureGroups(p: string) {
    if (groups[p]) return
    try {
      const g = await listGroups(p)
      groups = { ...groups, [p]: g.filter((x) => /^[A-Z]+\d/.test(x.name)) }
    } catch {
      /* typeahead is optional */
    }
  }

  const suggestions = $derived.by(() => {
    const list = groups[path]
    const s = q.trim().toLowerCase()
    if (!list || !s) return []
    const words = s.split(/\s+/)
    return list
      .filter((g) => g.name.toLowerCase().startsWith(s) || words.every((w) => g.description.toLowerCase().includes(w)))
      .sort((a, b) => Number(!a.name.toLowerCase().startsWith(s)) - Number(!b.name.toLowerCase().startsWith(s)) || a.name.length - b.name.length || a.name.localeCompare(b.name))
      .slice(0, 12)
  })

  const niceConcept = (c: string) => c.replace(/\s*\(in \d{4} inflation-adjusted dollars\)/i, '').replace(/^[A-Z\s,()-]+$/, (m) => m.charAt(0) + m.slice(1).toLowerCase())

  async function load(id: string, r?: BuilderRecipe | null) {
    const name = id.trim().toUpperCase()
    if (!name) return
    loading = true
    err = ''
    suggestOpen = false
    try {
      const vars = await groupVariables(path, name)
      if (!vars.length) throw new Error(`${name} has no estimate lines in this dataset.`)
      const t = parseTable(name, vars, niceConcept(vars[0]?.concept ?? ''))
      table = t
      q = name
      if (r && r.table === name && r.rules.length === t.dims.length) {
        rules = r.rules.map((x) => ({ ...x }))
        prefix = r.prefix
        total = !!r.total
        names = { ...(r.names ?? {}) }
        extra = (r.extra ?? []).map((x) => ({ ...x, lines: [...x.lines] }))
        weight = r.weight ?? draft.weight
      } else {
        rules = defaultRules(t)
        names = {}
        extra = []
        total = false
        prefix = drafts[0].columns[0]?.name.split('_')[0] ?? name
        weight = draft.weight
      }
      if (!label) label = t.concept
    } catch (e) {
      err = String((e as Error)?.message ?? e)
      table = null
    } finally {
      loading = false
    }
  }

  /** Open a version in the editor (its recipe, or nothing for lines the catalog set). */
  function open(i: number) {
    cur = i
    table = null
    err = ''
    q = drafts[i].table ?? ''
    ensureGroups(pathOf(drafts[i]))
    const r = drafts[i].recipe
    if (r) load(r.table, r)
  }

  onMount(() => open(cur))

  /** Keep what the editor holds in the current version before leaving it. */
  function stash() {
    if (!table || !recipe) return
    drafts[cur] = {
      ...drafts[cur],
      table: table.table,
      recipe: $state.snapshot(recipe) as BuilderRecipe,
      columns: $state.snapshot(columns) as OutColumn[],
      weight: dataset === 'acs5' ? weight : /^H/.test(table.table) ? 'households' : 'population',
      complete: !total && !extra.length && complete,
    }
  }

  function goTo(i: number) {
    if (i === cur) return
    stash()
    open(i)
  }

  /** Change the current version's source (its table is then picked again). */
  function setKind(k: Pick<Draft, 'dataset' | 'census' | 'from' | 'to'>) {
    drafts[cur] = { dataset: k.dataset, census: k.census, from: k.from, to: k.to, table: null, recipe: null, columns: [], weight: drafts[cur].weight }
    open(cur)
  }

  /** Change an ACS version's years without losing its table. */
  function setYears(from?: number, to?: number) {
    stash()
    drafts[cur] = { ...drafts[cur], from, to }
    ensureGroups(pathOf(drafts[cur]))
  }

  function addVersion(k: Pick<Draft, 'dataset' | 'census' | 'from' | 'to'>) {
    stash()
    drafts = [...drafts, { ...k, table: null, recipe: null, columns: [], weight: drafts[0].weight }]
    open(drafts.length - 1)
    adding_version = false
  }

  function removeVersion(i: number) {
    stash()
    drafts = drafts.filter((_, j) => j !== i)
    open(Math.min(cur > i ? cur - 1 : cur, drafts.length - 1))
  }

  /** Rebuild a version the catalog set by hand from its table, with the builder's controls. */
  function rebuild() {
    if (draft.table) load(draft.table, null)
  }

  let adding_version = $state(false)
  const ACS_YEARS = $derived(app.releases.acs.map((a) => a.year).filter((y) => y >= app.releases.censuses[0]))
  const used = $derived(new Set(drafts.map(versionKey)))
  /** Kinds a version can still be added as (a ranged ACS version can be added more than once). */
  const addable = $derived<Pick<Draft, 'dataset' | 'census' | 'from' | 'to'>[]>([
    ...app.releases.censuses.filter((c) => !used.has(`dec${c}`)).map((c) => ({ dataset: 'dec' as const, census: c })),
    ...(used.has('acs-') ? [] : [{ dataset: 'acs5' as const }]),
    { dataset: 'acs5' as const, from: app.plan.acs ?? app.latestYear, to: app.plan.acs ?? app.latestYear },
  ])
  /** The variable's output names, set by its first version; the others line up with them by position. */
  const primaryNames = $derived(cur === 0 ? null : drafts[0].columns.map((c) => c.name))
  const versionsNow = $derived(drafts.map((d, i): Version => ({ dataset: d.dataset, census: d.census, from: d.from, to: d.to, table: (i === cur && table ? table.table : d.table) ?? '', weight: d.weight, columns: i === cur && table ? columns : d.columns })))
  /** Which version each target year reads, for the year strip. */
  const strip = $derived.by(() => {
    if (!versionsNow.length) return []
    const probe = withVersions({ id: 'strip', label: '', group: '', dataset: versionsNow[0].dataset, table: '', weight: 'population', columns: versionsNow[0].columns, ...(inCensusYear !== 'run' ? { inCensusYear } : {}) }, versionsNow)
    const all = versionsOf(probe)
    return app.years.map((y) => {
      const census = censusFor(app.releases, y, app.options.census)
      const acs = acsFor(app.releases, y)
      const v = versionFor(probe, census, y, acs, app.options.censusYear)
      const i = v ? all.findIndex((x) => x === v || versionKey(x) === versionKey(v)) : -1
      return { y, i, text: v ? `${y}: ${versionName(v)}${v.table ? ` · ${v.table}` : ''}${v.dataset === 'acs5' && acs ? ` (ACS ${acs})` : v.dataset === 'dec' && y !== census ? ` (${census} counts)` : ''}` : `${y}: no version, skipped` }
    })
  })
  /** Census years with a census version: where the census-or-ACS choice applies. */
  const bothKinds = $derived(drafts.some((d) => d.dataset === 'dec') && drafts.some((d) => d.dataset === 'acs5'))
  const decYears = $derived(drafts.filter((d) => d.dataset === 'dec').map((d) => d.census ?? app.census).sort())
  const yearsOf = (i: number) => strip.filter((x) => x.i === i).map((x) => x.y)
  const span = (ys: number[]) => (ys.length ? (ys.length === 1 ? `${ys[0]}` : `${ys[0]}–${ys.at(-1)}`) : 'no years')
  const misfit = (i: number) => i > 0 && drafts[0].columns.length > 0 && versionsNow[i].columns.length > 0 && versionsNow[i].columns.length !== versionsNow[0].columns.length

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
            : prev.mode === 'pick'
              ? [{ name: 'Selected', values: [...(prev.pick ?? [])] }]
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

  function setBreaks(i: number, text: string) {
    const nums = [...new Set(text.split(/[\s,;]+/).map(Number).filter((n) => Number.isFinite(n) && n > 0))].sort((a, b) => a - b)
    rules[i] = { ...rules[i], breaks: nums }
  }

  function togglePick(i: number, v: string) {
    const cur = rules[i].pick ?? []
    rules[i] = { ...rules[i], pick: cur.includes(v) ? cur.filter((x) => x !== v) : [...cur, v] }
  }

  const recipe = $derived(
    table
      ? { dataset, ...(dataset === 'dec' ? { census: decCensus } : {}), table: table.table, rules, prefix, total, names, weight: dataset === 'acs5' ? weight : undefined, shares, moe: dataset === 'acs5' && moe, extra }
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

  const columns = $derived.by(() => {
    if (!table || !recipe) return []
    const cs = buildColumns(table, recipe)
    // Later versions write the first version's columns: names by position.
    return primaryNames ? cs.map((c, i) => ({ ...c, name: primaryNames[i] ?? c.name })) : cs
  })
  const complete = $derived(table ? isComplete(table, rules) : false)
  const usedLeaves = $derived(new Set(columns.flatMap((c) => c.terms.map((t) => t.v))))
  const dupNames = $derived(columns.map((c) => c.name).filter((n, i, a) => a.indexOf(n) !== i))
  const clash = $derived.by(() => {
    const others = app.chosen.filter((d) => d.id !== (editing?.id ?? '')).flatMap((d) => d.columns.map((c) => c.name))
    return columns.map((c) => c.name).filter((n) => others.includes(n))
  })
  // ---- Line list: one row per value of the dimensions that are not combined away, with the lines it sums.
  const COLORS = ['#6AA9E0', '#5BD49B', '#FF9A4D', '#C4A3E0', '#E8B07A', '#A9C7E8', '#F28B82', '#9FD3C7']
  const colorOf = (k: number) => (k < 0 ? 'transparent' : COLORS[k % COLORS.length])
  const active = $derived(table ? table.dims.filter((_, i) => rules[i]?.mode !== 'combine').map((d) => d.index) : [])
  /** The one dimension lines can be dragged along (when exactly one is not combined). */
  const dragDim = $derived(active.length === 1 ? table!.dims.findIndex((d) => d.index === active[0]) : -1)
  const baseCols = $derived(columns.slice(0, extraStart))
  interface Unit {
    key: string
    label: string
    value: string
    lines: string[]
    col: number
  }
  const units = $derived.by((): Unit[] => {
    if (!table) return []
    const colOf = new Map<string, number>()
    baseCols.forEach((c, k) => c.terms.forEach((t) => colOf.set(t.v, k)))
    const m = new Map<string, Unit>()
    for (const l of table.leaves) {
      const vals = active.map((i) => l.path[i] ?? '')
      const key = vals.join('\u0001')
      let u = m.get(key)
      if (!u) {
        u = { key, label: vals.filter(Boolean).join(' · ') || 'All lines', value: dragDim >= 0 ? (l.path[table.dims[dragDim].index] ?? '') : '', lines: [], col: colOf.get(l.v) ?? -1 }
        m.set(key, u)
      }
      u.lines.push(l.v)
    }
    const list = [...m.values()]
    return [...list.filter((u) => u.col >= 0).sort((a, b) => a.col - b.col), ...list.filter((u) => u.col < 0)]
  })
  const shortLine = (v: string) => v.replace(/^[A-Z]+\d+[A-Z]*_/, '_').replace(/[EN]$/, '')
  const linesText = (ls: string[]) => (ls.length <= 2 ? ls.map(shortLine).join(' + ') : `Σ ${ls.length} lines`)
  const formula = (ls: string[]) => (ls.length <= 2 ? ls.map((v) => v.replace(/[EN]$/, '')).join(' + ') : `Σ ${ls.length} lines`)

  /** Move a value of the drag dimension to the column holding `toValue`, out of every column (null), or into a new column ('new'). */
  function moveUnit(value: string, to: string | null | 'new') {
    if (dragDim < 0) return
    if (rules[dragDim].mode !== 'manual') setMode(dragDim, 'manual')
    const r = rules[dragDim]
    if (to === 'new') {
      addGroup(dragDim)
      moveValue(dragDim, value, (rules[dragDim].groups ?? []).length - 1)
    } else moveValue(dragDim, value, to == null ? -1 : groupOf(r, to))
    rules[dragDim] = { ...rules[dragDim], groups: (rules[dragDim].groups ?? []).filter((g) => g.values.length) }
    moving = null
  }
  /** Leave a whole output column out (its values move to "not counted"). */
  function dropColumn(k: number) {
    for (const u of units.filter((x) => x.col === k)) moveUnit(u.value, null)
  }
  const firstValueOf = (k: number) => units.find((u) => u.col === k)?.value ?? null
  function onDrop(e: DragEvent, to: string | null | 'new') {
    e.preventDefault()
    dropTarget = null
    const raw = e.dataTransfer?.getData('text/x-zds-value') ?? ''
    // Values travel as "v:<value>" so an empty value ("(none)") is not mistaken for a drop with no data.
    if (raw.startsWith('v:')) moveUnit(raw.slice(2), to)
  }

  /** Versions that still need a table, or whose columns do not line up with the first version's. */
  const unfinished = $derived(drafts.map((d, i) => ({ d, i })).filter(({ d, i }) => !(i === cur && table ? columns.length : d.columns.length)))
  const misfits = $derived(drafts.map((_, i) => i).filter(misfit))

  function save() {
    stash()
    if (unfinished.length || misfits.length) return
    const first = drafts[0]
    const vs: Version[] = drafts.map((d) => ({
      dataset: d.dataset,
      ...(d.dataset === 'dec' ? { census: d.census ?? app.census } : { ...(d.from != null ? { from: d.from, to: d.to } : {}) }),
      table: d.table!,
      weight: d.weight,
      columns: d.columns,
      complete: d.complete,
      ...(d.recipe ? { recipe: d.recipe } : {}),
    }))
    const r = first.recipe
    const base: VariableDef = {
      id: editing?.custom ? editing.id : `custom_${versionKey(first).replace(/-$/, '')}_${first.table}_${(r?.prefix ?? first.columns[0]?.name ?? 'X').replace(/[^A-Za-z0-9]/g, '')}`.toLowerCase(),
      label: label.trim() || first.table || 'Custom variable',
      group: 'My variables',
      dataset: first.dataset,
      table: first.table!,
      weight: first.weight,
      columns: first.columns,
      shares: shares || undefined,
      moe: moe && drafts.some((d) => d.dataset === 'acs5') ? true : undefined,
      inCensusYear: inCensusYear !== 'run' && bothKinds ? inCensusYear : undefined,
      custom: true,
    }
    const def = withVersions(base, vs)
    app.saveCustom(def)
    // Editing a catalog row replaces it in the selection with the customised copy.
    if (editing && !editing.custom && editing.id !== def.id) app.toggle(editing.id, false)
    if (editing?.custom && editing.id !== def.id) app.removeCustom(editing.id)
    app.toast('ok', `${def.label}: ${def.columns.length} columns${vs.length > 1 ? ` in ${vs.length} versions` : ''} saved to My variables.`)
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
  /** The year the preview is computed for: the current year when this version is the one it reads, else its latest. */
  const previewYear = $derived(yearsOf(cur).includes(app.year) ? app.year : (yearsOf(cur).at(-1) ?? (dataset === 'dec' ? decCensus : app.year)))
  const previewCensus = $derived(dataset === 'dec' ? decCensus : app.options.census)
  const previewSig = $derived(table ? JSON.stringify([dataset, decCensus, table.table, weight, app.options.allocation, previewYear, previewCensus, columns.map((c) => [c.name, c.terms])]) : '')
  $effect(() => {
    const sig = previewSig
    clearTimeout(previewTimer)
    if (!sig || !table || !columns.length || !app.hasKey || !app.zones) return
    previewTimer = setTimeout(async () => {
      const seq = ++previewSeq
      previewBusy = true
      previewErr = ''
      try {
        const def = { id: 'preview', label, group: '', dataset, ...(dataset === 'dec' ? { census: decCensus } : {}), table: table!.table, weight: dataset === 'acs5' ? weight : /^H/.test(table!.table) ? 'households' : 'population', columns: $state.snapshot(columns) } as VariableDef
        const res = await previewDef({
          def,
          lines: [...table!.leaves.map((l) => l.v), ...(table!.total ? [table!.total] : [])],
          key: app.key.trim(),
          geoKey: app.geoKey,
          bbox: app.zones!.bbox,
          year: previewYear,
          idField: app.idField,
          allocation: app.options.allocation,
          census: previewCensus,
          censusYear: app.options.censusYear,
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
  /** Preview headers drop the prefix the columns share, so they fit the panel. */
  const shortName = (n: string) => (prefix && n.startsWith(prefix + '_') ? n.slice(prefix.length + 1) : n)
</script>

<div class="wrap">
  <main class="scroll">
    <div class="inner">
      <nav class="crumb"><button type="button" onclick={cancel}>Variables</button><Icon name="chev" size={14} /><span>{editing ? `Edit ${editing.label}` : 'New custom variable'}</span></nav>
      <div class="sec">
        <h1>Build your own variable</h1>
        <p class="lead">Pick any table. Its dimensions are read from the Census labels, so the same controls work for age, vehicles, tenure, commute mode or anything else.</p>
      </div>

      <section class="vers card">
        <div class="vh">
          <h2>Versions</h2>
          <span class="mono">one table per source and years · the run picks one for each year</span>
        </div>
        <div class="vchips">
          {#each drafts as d, i}
            {@const t = i === cur && table ? table.table : d.table}
            <div class="vchip" class:on={i === cur} class:bad={misfit(i)}>
              <button class="vb" type="button" aria-pressed={i === cur} onclick={() => goTo(i)}>
                <i class="sw" style:background={COLORS[i % COLORS.length]}></i>
                <span class="vn">{versionName(d)}{#if i === 0 && drafts.length > 1}<small> · names</small>{/if}</span>
                <span class="mono vt">{t ?? 'pick a table'}</span>
                <small class="mono vy">{span(yearsOf(i))}</small>
              </button>
              {#if drafts.length > 1}<button class="mini" type="button" aria-label="Remove the {versionName(d)} version" title="Remove this version" onclick={() => removeVersion(i)}><Icon name="x" size={12} /></button>{/if}
            </div>
          {/each}
          <div class="vadd">
            <button class="btn sm outline" type="button" aria-expanded={adding_version} onclick={() => (adding_version = !adding_version)}><Icon name="plus" size={13} />Add version</button>
            {#if adding_version}
              <ul class="vmenu card">
                {#each addable as k}
                  <li><button type="button" onclick={() => addVersion(k)}>{k.from != null ? 'ACS for some years…' : k.dataset === 'acs5' ? 'ACS, all years' : `${k.census} census`}</button></li>
                {/each}
              </ul>
            {/if}
          </div>
        </div>
        <div class="ystrip" role="list" aria-label="Version each target year reads">
          {#each strip as x (x.y)}
            <span role="listitem" class="yc" class:none={x.i < 0} class:here={x.y === app.year} style:--c={x.i >= 0 ? COLORS[x.i % COLORS.length] : undefined} title={x.text}>{String(x.y).slice(2)}</span>
          {/each}
        </div>
        {#if bothKinds}
          <div class="cy" role="radiogroup" aria-label="Source in census years">
            <span>In census years ({decYears.join(', ')}), read</span>
            <label><input type="radio" name="cy" checked={inCensusYear === 'run'} onchange={() => (inCensusYear = 'run')} />as Year & sources says <small>({app.options.censusYear === 'acs' ? 'ACS' : 'census count'})</small></label>
            <label><input type="radio" name="cy" checked={inCensusYear === 'census'} onchange={() => (inCensusYear = 'census')} />the census count</label>
            <label><input type="radio" name="cy" checked={inCensusYear === 'acs'} onchange={() => (inCensusYear = 'acs')} />the ACS estimate</label>
          </div>
        {/if}
        {#if strip.some((x) => x.i < 0)}
          <p class="vnote">No version for {span(strip.filter((x) => x.i < 0).map((x) => x.y))}{strip.filter((x) => x.i < 0).length > 2 && strip.filter((x) => x.i < 0).some((x, k, a) => k && x.y !== a[k - 1].y + 1) ? ' (some years)' : ''}: the variable is skipped there.</p>
        {/if}
      </section>

      <div class="pick">
        <div class="seg" role="group" aria-label="Source of this version">
          <button type="button" aria-pressed={dataset === 'acs5'} onclick={() => dataset !== 'acs5' && setKind(used.has('acs-') ? { dataset: 'acs5', from: app.plan.acs ?? app.latestYear, to: app.plan.acs ?? app.latestYear } : { dataset: 'acs5' })}>ACS 5-year</button>
          {#each app.releases.censuses as c}
            {@const mine = dataset === 'dec' && decCensus === c}
            <button type="button" aria-pressed={mine} disabled={!mine && used.has(`dec${c}`)} title={!mine && used.has(`dec${c}`) ? `Another version is the ${c} census` : undefined} onclick={() => !mine && setKind({ dataset: 'dec', census: c })}>Census {c}</button>
          {/each}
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
      {#if dataset === 'acs5'}
        <div class="yrs">
          <span>Used for</span>
          <select class="select sm" aria-label="ACS releases this version is used for" value={draft.from == null ? 'all' : 'range'}
            onchange={(e) => (e.currentTarget.value === 'all' ? setYears() : setYears(app.plan.acs ?? app.latestYear, app.plan.acs ?? app.latestYear))}>
            <option value="all" disabled={draft.from != null && used.has('acs-')}>every ACS release</option>
            <option value="range">ACS releases from</option>
          </select>
          {#if draft.from != null}
            <select class="select sm" aria-label="First release" value={draft.from} onchange={(e) => setYears(+e.currentTarget.value, Math.max(+e.currentTarget.value, draft.to ?? 0))}>
              {#each ACS_YEARS as y}<option value={y}>{y}</option>{/each}
            </select>
            <span>to</span>
            <select class="select sm" aria-label="Last release" value={draft.to} onchange={(e) => setYears(Math.min(draft.from ?? +e.currentTarget.value, +e.currentTarget.value), +e.currentTarget.value)}>
              {#each ACS_YEARS as y}<option value={y}>{y}</option>{/each}
            </select>
          {/if}
          <small>tables listed from ACS {acsYearOf(draft)}{draft.from == null ? ' (the year’s release)' : ''}</small>
        </div>
      {/if}
      <div class="often">
        <span>Often used:</span>
        {#each OFTEN[dataset] as [id, name]}
          <button type="button" class:on={table?.table === id} onclick={() => load(id)}><span class="mono">{id}</span>{name}</button>
        {/each}
      </div>
      {#if err}<div class="alert bad"><Icon name="alert" />{err}</div>{/if}

      {#if table}
        <div class="cols2">
          <section class="card dims">
            <div class="dsh"><h2>Dimensions</h2><span class="mono">read from the table's labels</span></div>
            {#each table.dims as d, i (i)}
              {@const r = rules[i]}
              {@const mis = r.mode === 'breaks' && d.bounds ? binValues(d, r.breaks ?? []).misaligned : []}
              <div class="dim">
                <div class="dh">
                  <span class="dt">{d.title}<small class="mono">{d.values.length} values{d.bounds ? ' · ordered' : ''}</small></span>
                  <div class="seg" role="group" aria-label="How to use {d.title}">
                    <button type="button" aria-pressed={r.mode === 'combine'} onclick={() => setMode(i, 'combine')}>Combine</button>
                    <button type="button" aria-pressed={r.mode === 'keep'} onclick={() => setMode(i, 'keep')}>Keep</button>
                    {#if d.bounds}<button type="button" aria-pressed={r.mode === 'breaks'} onclick={() => setMode(i, 'breaks')}>Breakpoints</button>{/if}
                    <button type="button" aria-pressed={r.mode === 'pick'} onclick={() => setMode(i, 'pick')}>Pick</button>
                    <button type="button" aria-pressed={r.mode === 'manual'} onclick={() => setMode(i, 'manual')}>Manual</button>
                  </div>
                </div>
                {#if r.mode === 'breaks'}
                  <label class="brk">
                    <span>Breakpoints</span>
                    <input
                      class="input sm mono"
                      value={(r.breaks ?? []).join(', ')}
                      placeholder="e.g. 5, 18, 65"
                      aria-label="Breakpoints for {d.title}"
                      onchange={(e) => setBreaks(i, e.currentTarget.value)}
                    />
                  </label>
                  {#if mis.length}<div class="alert warn"><Icon name="alert" />Break {mis.join(', ')} falls inside a Census category; that category stays in the lower group.</div>{/if}
                {:else if r.mode === 'pick'}
                  <div class="vals">
                    {#each d.values as v}
                      <label class="val pickv" class:off={!(r.pick ?? []).includes(v)}><input class="check" type="checkbox" checked={(r.pick ?? []).includes(v)} onchange={() => togglePick(i, v)} />{v || '(none)'}</label>
                    {/each}
                  </div>
                {/if}
              </div>
            {/each}
            <ul class="lines-list scroll" aria-label="Table lines by output column">
              {#each units as u, n (u.key)}
                {@const first = u.col >= 0 && (n === 0 || units[n - 1].col !== u.col)}
                {@const firstOut = u.col < 0 && (n === 0 || units[n - 1].col >= 0)}
                {#if firstOut}<li class="outh">Not counted</li>{/if}
                <li
                  class="unit"
                  class:sep={first && n > 0}
                  class:out={u.col < 0}
                  class:picked={moving === u.value && dragDim >= 0}
                  draggable={dragDim >= 0}
                  ondragstart={(e) => { e.dataTransfer?.setData('text/x-zds-value', `v:${u.value}`); moving = null }}
                  ondragover={(e) => { if (dragDim >= 0) { e.preventDefault(); dropTarget = `u:${u.col}` } }}
                  ondrop={(e) => onDrop(e, u.col >= 0 ? firstValueOf(u.col) : null)}
                >
                  {#if dragDim >= 0}
                    <button class="grip" type="button" aria-label="Move {u.label}" aria-pressed={moving === u.value} onclick={() => (moving = moving === u.value ? null : u.value)}><Icon name="grip" size={12} /></button>
                  {:else}<span class="grip"></span>{/if}
                  <i class="sw" style:background={colorOf(u.col)}></i>
                  <span class="ul">{u.label}</span>
                  <span class="mono uc" title={u.lines.join(' + ')}>{linesText(u.lines)}</span>
                  <span class="mono un">{first ? (baseCols[u.col]?.name ?? '') : ''}</span>
                </li>
              {/each}
            </ul>
            <p class="dfoot">Each dimension can be combined, kept, binned or hand-grouped.{#if dragDim >= 0} Drag any line to move it between columns.{/if}</p>
          </section>

          <section class="outs">
            <div class="oh"><h2>Output columns · {columns.length}{#if primaryNames && columns.length !== primaryNames.length}<span class="badge bad">the first version has {primaryNames.length}</span>{/if}</h2><button class="btn sm outline" type="button" onclick={() => startAdd()}><Icon name="plus" size={13} />Add column</button></div>
            {#each columns as c, k (k)}
              {@const gen = generated[k]?.name ?? c.name}
              {@const xi = k - extraStart}
              {@const tv = xi < 0 ? firstValueOf(k) : null}
              <div
                class="ocard card"
                class:added={xi >= 0}
                class:over={dropTarget === `c:${k}`}
                role="group"
                aria-label="Column {c.name}"
                ondragover={(e) => { if (dragDim >= 0 && xi < 0) { e.preventDefault(); dropTarget = `c:${k}` } }}
                ondragleave={() => dropTarget === `c:${k}` && (dropTarget = null)}
                ondrop={(e) => xi < 0 && onDrop(e, tv)}
              >
                <div class="och">
                  <i class="sw" style:background={xi < 0 ? colorOf(k) : 'var(--muted2)'}></i>
                  {#if xi >= 0}
                    <input
                      class="input sm mono"
                      class:bad={dupNames.includes(c.name) || clash.includes(c.name)}
                      value={c.name}
                      aria-label="Column name for {c.label}"
                      onchange={(e) => (extra = extra.map((x, j) => (j === xi ? { ...x, name: e.currentTarget.value.trim().toUpperCase().replace(/[^A-Z0-9_]/g, '_') } : x)))}
                    />
                    <button class="mini" type="button" aria-label="Edit {c.name}" onclick={() => startAdd(xi)}><Icon name="edit" size={13} /></button>
                    <button class="mini" type="button" aria-label="Remove {c.name}" onclick={() => (extra = extra.filter((_, j) => j !== xi))}><Icon name="x" size={14} /></button>
                  {:else}
                    <input
                      class="input sm mono"
                      class:bad={dupNames.includes(c.name) || clash.includes(c.name)}
                      value={c.name}
                      disabled={!!primaryNames}
                      aria-label="Column name for {c.label}"
                      onchange={(e) => {
                        const v = e.currentTarget.value.trim().toUpperCase().replace(/[^A-Z0-9_]/g, '_')
                        names = v && v !== gen ? { ...names, [gen]: v } : Object.fromEntries(Object.entries(names).filter(([key]) => key !== gen))
                      }}
                    />
                    {#if dragDim >= 0}<button class="mini" type="button" aria-label="Leave {c.name} out" title="Leave these lines out" onclick={() => dropColumn(k)}><Icon name="x" size={14} /></button>{/if}
                  {/if}
                </div>
                <div class="ocb">
                  <span class="ocl">{c.label}{#if xi >= 0}<span class="badge">added</span>{/if}</span>
                  <span class="mono ocf" title={c.terms.map((t) => t.v).join(' + ')}>{formula(c.terms.map((t) => t.v))}</span>
                </div>
                {#if moving != null && xi < 0 && units.find((u) => u.value === moving)?.col !== k}
                  <button class="btn sm movehere" type="button" onclick={() => moveUnit(moving!, tv)}>Move “{moving || '(none)'}” here</button>
                {/if}
              </div>
            {/each}
            {#if dragDim >= 0}
              <div class="dropz" class:over={dropTarget === 'new'} role="group" aria-label="New column"
                ondragover={(e) => { e.preventDefault(); dropTarget = 'new' }} ondragleave={() => dropTarget === 'new' && (dropTarget = null)} ondrop={(e) => onDrop(e, 'new')}>
                {#if moving != null}
                  <button class="btn sm ghost" type="button" onclick={() => moveUnit(moving!, 'new')}>Move “{moving || '(none)'}” to a new column</button>
                  <button class="btn sm ghost" type="button" onclick={() => moveUnit(moving!, null)}>Leave it out</button>
                {:else}Drop a line here for a new column{/if}
              </div>
            {/if}
            {#if adding}
              <div class="adder card">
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
            {#if extra.length}
              <div class="status warn"><Icon name="info" size={15} /><span>Added columns reuse lines from the others, so the parts-add-up check is off for this variable.</span></div>
            {:else if complete && !total}
              <div class="status ok"><Icon name="check" size={15} /><span>Every line is used once. Columns add up to <span class="mono">{table.total?.replace(/[EN]$/, '')}</span>.</span></div>
            {:else if !complete}
              <div class="status warn"><Icon name="info" size={15} /><span>{usedLeaves.size} of {table.leaves.length} lines used: some values are left out, so the columns are a subset of the total.</span></div>
            {:else}
              <div class="status ok"><Icon name="check" size={15} /><span>Every line is used once, plus the table total.</span></div>
            {/if}
            {#if dupNames.length}<div class="alert bad"><Icon name="alert" />Repeated names: {[...new Set(dupNames)].join(', ')}</div>{/if}
            {#if clash.length}<div class="alert warn"><Icon name="alert" />Already used by another selected variable: {clash.join(', ')}</div>{/if}
          </section>
        </div>
      {:else if !loading && !err && draft.columns.length && !draft.recipe}
        <div class="fixed card">
          <div class="dsh"><h2>{draft.table}: lines set by the catalog</h2><button class="btn sm outline" type="button" onclick={rebuild}>Rebuild from {draft.table}</button></div>
          <ul>
            {#each draft.columns as c, k}
              <li><span class="mono">{drafts[0].columns[k]?.name ?? c.name}</span><span>{c.label}</span><span class="mono ocf">{c.terms.map((t) => `${t.sign === -1 ? '− ' : ''}${t.v.replace(/[EN]$/, '')}`).join(' + ')}</span></li>
            {/each}
          </ul>
        </div>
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
      {#if primaryNames}
        <div class="fld">Column names<small>Set by the first version ({versionName(drafts[0])}); this version's columns line up with them by position.</small></div>
      {:else}
        <label class="fld">Column prefix<input class="input mono" bind:value={prefix} oninput={() => (names = {})} /></label>
      {/if}
      {#if dataset === 'acs5'}
        <label class="fld">
          Split block groups to blocks by
          <select class="select" bind:value={weight}>
            <option value="households">Households · Decennial {app.census}</option>
            <option value="population">Population · Decennial {app.census}</option>
            <option value="housing">Housing units · Decennial {app.census}</option>
            <option value="area">Land area</option>
          </select>
          <small>Use population for person tables (age, poverty, race); households for household tables.</small>
        </label>
      {:else}
        <div class="fld">Allocation<small>Census tables are read at block level and counted exactly. Tables published only for tracts (PCT tables) are split to blocks by {table?.table.startsWith('H') ? 'households' : 'population'}.</small></div>
      {/if}
      <div class="fld">
        <h3 class="eyebrow">Write</h3>
        <div class="writes">
          <label><input class="check" type="checkbox" checked disabled />Counts</label>
          <label><input class="check" type="checkbox" bind:checked={shares} />Shares of the table total<small class="mono">_SH</small></label>
          <label class:dis={dataset !== 'acs5'}><input class="check" type="checkbox" bind:checked={moe} disabled={dataset !== 'acs5'} />Margins of error<small class="mono">_M · ACS only</small></label>
          <label><input class="check" type="checkbox" bind:checked={total} />The table total<small class="mono">{prefix || 'PREFIX'}_TOT</small></label>
        </div>
      </div>
      {#if table}
        <section class="prev">
          <h3 class="eyebrow">Preview · {preview?.zones.length || 3} zones{#if previewBusy}<span class="spin"></span>{/if}</h3>
          {#if !app.hasKey}
            <p class="pnote">Add a Census key on Year & sources to preview real values for your zones.</p>
          {:else if previewErr}
            <div class="alert bad"><Icon name="alert" />{previewErr}</div>
          {:else if preview && preview.zones.length}
            <div class="tw scroll">
              <table>
                <thead><tr><th>{app.idField}</th>{#each columns as c}<th class="num" title={c.name}>{shortName(c.name)}</th>{/each}</tr></thead>
                <tbody>
                  {#each preview.zones as z (z.zid)}
                    <tr><td class="mono">{z.id}</td>{#each columns as _, i}<td class="num">{fmtNum(z.values[i] ?? 0)}</td>{/each}</tr>
                  {/each}
                </tbody>
              </table>
            </div>
            <p class="pnote">{preview.source}. The three most populous zones, computed the way the run will; only their counties are fetched.</p>
          {:else}
            <p class="pnote">{previewBusy ? 'Fetching the table for these zones…' : 'Waiting for the zones’ blocks…'}</p>
          {/if}
        </section>
      {/if}
      <p class="fine">Saved variables live in this browser and travel inside recipe.json, so a colleague who opens your recipe gets them too.</p>
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={cancel}>Cancel</button>
      {#if unfinished.length || misfits.length}
        <span class="why">{unfinished.length ? `Pick a table for ${unfinished.map(({ d }) => versionName(d)).join(', ')}, or remove it` : `${misfits.map((i) => versionName(drafts[i])).join(', ')}: ${versionsNow[misfits[0]].columns.length} columns, the first version has ${versionsNow[0].columns.length}`}</span>
      {/if}
      <button class="btn primary" type="button" disabled={unfinished.length > 0 || misfits.length > 0 || dupNames.length > 0} onclick={save}><Icon name="plus" size={15} />{editing ? 'Save' : 'Add'} {versionsNow[0].columns.length} column{versionsNow[0].columns.length === 1 ? '' : 's'}{drafts.length > 1 ? ` · ${drafts.length} versions` : ''}</button>
    </div>
  </aside>
</div>

<style>
  .vers {
    display: flex;
    flex-direction: column;
    gap: 10px;
    padding: 14px 16px;
  }
  .vh {
    display: flex;
    align-items: baseline;
    gap: 12px;
  }
  .vh h2 {
    margin: 0;
    font-size: 15px;
  }
  .vh .mono {
    font-size: 11px;
    color: var(--muted2);
  }
  .vchips {
    display: flex;
    flex-wrap: wrap;
    gap: 8px;
    align-items: stretch;
  }
  .vchip {
    display: flex;
    align-items: center;
    border: 1px solid var(--line);
    border-radius: 10px;
    padding-right: 4px;
  }
  .vchip.on {
    border-color: var(--accent);
    box-shadow: 0 0 0 1px var(--accent);
  }
  .vchip.bad {
    border-color: var(--bad);
  }
  .vb {
    display: grid;
    grid-template-columns: auto auto;
    column-gap: 8px;
    align-items: center;
    padding: 7px 10px;
    background: none;
    border: 0;
    color: inherit;
    text-align: left;
    cursor: pointer;
  }
  .vb .sw {
    grid-row: span 2;
  }
  .vn {
    font-size: 13px;
    font-weight: 500;
  }
  .vn small {
    font-weight: 400;
    color: var(--muted2);
  }
  .vt,
  .vy {
    font-size: 11px;
    color: var(--muted2);
  }
  .vy {
    grid-column: 2;
  }
  .vt {
    grid-column: 2;
  }
  .vadd {
    position: relative;
    display: flex;
    align-items: center;
  }
  .vmenu {
    position: absolute;
    top: 100%;
    left: 0;
    z-index: 5;
    margin: 4px 0 0;
    padding: 4px;
    list-style: none;
    min-width: 190px;
  }
  .vmenu button {
    width: 100%;
    padding: 7px 10px;
    background: none;
    border: 0;
    border-radius: 6px;
    color: inherit;
    text-align: left;
    font-size: 13px;
    cursor: pointer;
  }
  .vmenu button:hover {
    background: var(--accent-soft);
  }
  .ystrip {
    display: flex;
    gap: 2px;
  }
  .yc {
    flex: 1;
    min-width: 0;
    padding: 3px 0 2px;
    border-radius: 3px;
    background: color-mix(in srgb, var(--c) 35%, transparent);
    border-bottom: 2px solid var(--c);
    font-family: var(--mono);
    font-size: 10px;
    text-align: center;
    color: var(--muted);
  }
  .yc.none {
    background: var(--bad-bg);
    border-bottom-color: var(--bad);
    color: var(--bad);
  }
  .yc.here {
    outline: 1.5px solid var(--text, currentColor);
    outline-offset: 1px;
    font-weight: 600;
  }
  .cy {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px 14px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .cy label {
    display: inline-flex;
    align-items: center;
    gap: 5px;
    color: var(--text, inherit);
    cursor: pointer;
  }
  .cy small {
    color: var(--muted2);
  }
  .vnote {
    margin: 0;
    font-size: 12px;
    color: var(--bad);
  }
  .yrs {
    display: flex;
    align-items: center;
    gap: 8px;
    font-size: 13px;
    flex-wrap: wrap;
  }
  .yrs .select {
    width: auto;
    min-width: 0;
  }
  .yrs small {
    color: var(--muted2);
    font-size: 11.5px;
  }
  .fixed {
    padding: 14px 16px;
  }
  .fixed ul {
    margin: 8px 0 0;
    padding: 0;
    list-style: none;
  }
  .fixed li {
    display: grid;
    grid-template-columns: 110px 1fr auto;
    gap: 10px;
    padding: 6px 0;
    border-bottom: 1px solid var(--line);
    font-size: 12.5px;
  }
  .why {
    flex: 1;
    font-size: 12px;
    color: var(--bad);
  }
  .badge.bad {
    margin-left: 8px;
    background: var(--bad-bg);
    color: var(--bad);
  }
  .movehere {
    border-style: dashed;
  }
  .adder {
    display: flex;
    flex-direction: column;
    gap: 8px;
    padding: 12px 14px;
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
    padding: 7px 10px;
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
  .pnote {
    margin: 0;
    font-size: 12px;
    line-height: 1.5;
    color: var(--muted2);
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
    min-width: 0;
    overflow: hidden;
  }
  .dim {
    padding: 12px 16px;
    display: flex;
    flex-direction: column;
    gap: 10px;
    border-bottom: 1px solid var(--line);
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
    min-height: 32px;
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
    flex: 1 1 360px;
    max-width: 360px;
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
  .footer {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 22px;
    border-top: 1px solid var(--line);
  }
  .cols2 {
    display: grid;
    grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
    gap: 16px;
    align-items: start;
  }
  @media (max-width: 1180px) {
    .cols2 {
      grid-template-columns: minmax(0, 1fr);
    }
  }
  .dsh {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 16px;
    border-bottom: 1px solid var(--line);
  }
  .dsh .mono {
    font-size: 11.5px;
    color: var(--muted2);
  }
  .brk {
    display: flex;
    align-items: center;
    gap: 12px;
    font-size: 13px;
    color: var(--muted);
  }
  .brk .input {
    flex: 1;
  }
  .lines-list {
    list-style: none;
    margin: 0;
    padding: 4px 0;
    max-height: 560px;
  }
  .outh {
    padding: 12px 16px 4px 42px;
    border-top: 1px dashed var(--line3);
    font-size: 11px;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    color: var(--faint);
  }
  .unit {
    display: grid;
    grid-template-columns: 18px 8px minmax(0, 1fr) auto 84px;
    gap: 10px;
    align-items: center;
    padding: 6px 16px;
    font-size: 13px;
  }
  .unit[draggable='true'] {
    cursor: grab;
  }
  .unit.sep {
    border-top: 1px dashed var(--line3);
    margin-top: 2px;
    padding-top: 8px;
  }
  .unit.out .ul {
    color: var(--faint);
  }
  .unit.picked {
    background: var(--accent-soft);
  }
  .grip {
    width: 18px;
    height: 20px;
    display: grid;
    place-items: center;
    padding: 0;
    border: 0;
    border-radius: 4px;
    background: none;
    color: var(--faint);
    cursor: grab;
  }
  .grip[aria-pressed='true'] {
    color: var(--accent);
  }
  .sw {
    width: 8px;
    height: 8px;
    border-radius: 2px;
  }
  .ul {
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .uc {
    font-size: 11px;
    color: var(--muted2);
    white-space: nowrap;
  }
  .un {
    font-size: 11px;
    color: var(--muted);
    text-align: right;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .dfoot {
    margin: 0;
    padding: 10px 16px 14px;
    border-top: 1px solid var(--line);
    font-size: 12px;
    line-height: 1.5;
    color: var(--muted2);
  }
  .outs {
    display: flex;
    flex-direction: column;
    gap: 10px;
    min-width: 0;
  }
  .ocard {
    display: flex;
    flex-direction: column;
    gap: 10px;
    padding: 12px 14px;
    transition: border-color 0.1s;
  }
  .ocard.over {
    border-color: var(--accent);
    box-shadow: 0 0 0 1px var(--accent);
  }
  .och {
    display: flex;
    align-items: center;
    gap: 10px;
  }
  .och .input {
    flex: 1;
    min-width: 0;
  }
  .ocb {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .ocl {
    display: flex;
    align-items: center;
    gap: 6px;
    min-width: 0;
  }
  .ocf {
    font-size: 11.5px;
    color: var(--muted2);
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .dropz {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: center;
    gap: 8px;
    min-height: 48px;
    padding: 8px;
    border: 1px dashed var(--line3);
    border-radius: 12px;
    font-size: 12.5px;
    color: var(--faint);
  }
  .dropz.over {
    border-color: var(--accent);
    color: var(--link);
  }
  .status {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    padding: 12px 14px;
    border-radius: 12px;
    font-size: 13px;
    line-height: 1.5;
  }
  .status.ok {
    background: var(--ok-bg);
    color: var(--ok-text);
  }
  .status.warn {
    background: var(--raised);
    color: var(--muted);
  }
  .status :global(svg) {
    flex: none;
    margin-top: 2px;
  }
  .btn.outline {
    border: 1px solid var(--line3);
    background: transparent;
    color: var(--muted);
  }
  .prev {
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .prev h3 {
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .prev .tw {
    border: 1px solid var(--line);
    border-radius: 10px;
    overflow-x: auto;
  }
  .prev tr:last-child td {
    border-bottom: 0;
  }
</style>
