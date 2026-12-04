<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import { app, needsKey, sourceOf } from '../lib/state.svelte'
  import { PRESETS } from '../lib/catalog'
  import type { VariableDef, Weight } from '../lib/types'

  let q = $state('')
  const DATASET: Record<VariableDef['dataset'], string> = { acs5: 'ACS', dec: 'DEC', tiger: 'TIGER', nces: 'NCES' }
  const WEIGHT_TEXT: Record<Weight, string> = { households: 'households', population: 'population', housing: 'housing units', area: 'land area', gq: 'group quarters' }
  /** Group colours, as on the design board. */
  const GROUP_COLOR: Record<string, string> = {
    'My variables': '#FFB37A',
    'Population & housing': '#A9C7E8',
    'Household segments': '#6AA9E0',
    Employment: '#FF9A4D',
    'Business & commute': '#E8B07A',
    Education: '#5BD49B',
    Equity: '#C4A3E0',
  }
  const colorOf = (g: string) => GROUP_COLOR[g] ?? 'var(--muted2)'

  const match = (d: VariableDef) => {
    const s = q.trim().toLowerCase()
    if (!s) return true
    return [d.label, d.table, d.group, ...d.columns.map((c) => c.name + ' ' + c.label)].join(' ').toLowerCase().includes(s)
  }
  const groupOf = (d: VariableDef) => (d.custom ? 'My variables' : d.group)
  const groups = $derived.by(() => {
    const out = new Map<string, VariableDef[]>()
    for (const d of app.allDefs) {
      if (!match(d)) continue
      out.set(groupOf(d), [...(out.get(groupOf(d)) ?? []), d])
    }
    return [...out]
  })
  const colsOf = (d: VariableDef) => d.columns.length + app.extraColumns(d).length
  /** Columns selected / available per group, for the selection bars and group headers. */
  const tally = $derived.by(() => {
    const m = new Map<string, { on: number; all: number }>()
    for (const d of app.allDefs) {
      const t = m.get(groupOf(d)) ?? { on: 0, all: 0 }
      t.all += colsOf(d)
      if (app.selected.includes(d.id)) t.on += colsOf(d)
      m.set(groupOf(d), t)
    }
    return m
  })
  const groupOrder = $derived([...new Set(app.allDefs.map(groupOf))].sort((a, b) => (a === 'My variables' ? -1 : b === 'My variables' ? 1 : 0)))
  const chosenDefs = $derived(app.selected.map((id) => app.allDefs.find((d) => d.id === id)).filter((d): d is VariableDef => !!d))
  const allNames = $derived(app.chosen.flatMap((d) => [...d.columns.map((c) => c.name), ...app.extraColumns(d)]))
  const longNames = $derived(allNames.filter((n) => n.length > 10))
  const preview = $derived(allNames.slice(0, 3).join(' · ') + (allNames.length > 3 ? ' …' : ''))
  const groupings = $derived(chosenDefs.filter((d) => d.recipe && d.columns.length > 1))
  /** Short chip text for a grouping's columns: "under $15,000" → "< $15k". */
  const chip = (label: string) =>
    label
      .replace(/^(Income|Households?|Household income) /i, '')
      .replace(/\$(\d{1,3}),999/g, (_, n) => `$${Number(n) + 1}k`)
      .replace(/\$(\d{1,3}),000/g, '$$$1k')
      .replace(/\$(\d+)k to \$(\d+)k/g, '$$$1–$2k')
      .replace(/\$(\d{1,3}),(\d{3}),000/g, '$$$1.$2M')
      .replace(/^(under|less than) /i, '< ')
      .replace(/ to /g, '–')
      .replace(/ or more$/i, ' +')
  const presetActive = (ids: string[]) => ids.length === app.selected.filter((s) => !app.mine.some((m) => m.id === s)).length && ids.every((i) => app.selected.includes(i))
  const shown = (d: VariableDef) => (app.hasKey ? app.forYear(d) : d)
  const weightOf = (d: VariableDef) => app.weights[d.id] ?? d.weight
  const weightText = (d: VariableDef) => (d.dataset === 'acs5' ? `${WEIGHT_TEXT[weightOf(d)]} ${app.census}` : d.dataset === 'nces' ? 'school point' : `${app.census} block exact`)
  const hasProblems = $derived(app.duplicateColumns.length > 0 || (longNames.length > 0 && !app.naming.shpSafe) || app.blocked.length > 0 || app.flagged.length > 0)
  const coarse = $derived(app.flagged.filter((f) => f.a.level))
  const skipped = $derived(app.flagged.filter((f) => !f.a.level))
  const canEdit = (d: VariableDef) => d.dataset === 'acs5' || d.dataset === 'dec'
</script>

<div class="wrap">
  <main class="scroll">
    <div class="inner">
      <div class="top">
        <div class="sec">
          <h1>Variables</h1>
          <p class="lead">
            A curated catalog of the inputs travel and land-use models ask for. Every row is a definition (table, lines, weight): open one in the
            builder to change it, or build your own from any Census table.
          </p>
        </div>
        <div class="tools">
          <label class="search">
            <Icon name="search" size={15} />
            <input type="search" placeholder="Search by name, field or table, e.g. B19001" aria-label="Search variables" bind:value={q} />
          </label>
          <div class="presets">
            {#each Object.entries(PRESETS) as [name, ids]}
              <button type="button" class:on={presetActive(ids)} onclick={() => app.applyPreset(name)}>{name}</button>
            {/each}
          </div>
        </div>
        <button class="btn primary sm custom" type="button" onclick={() => app.openBuilder(null)}><Icon name="plus" size={14} />Custom variable</button>
      </div>

      {#if !app.hasKey}
        <div class="alert warn">
          <Icon name="key" size={16} />
          <span>No Census key: ACS and Decennial rows are skipped, and population and dwelling units come from {app.census} block counts instead. <button class="linkbtn" type="button" onclick={() => app.go('sources')}>Add a key</button></span>
        </div>
      {/if}

      <div class="card table">
        <div class="th">
          <span></span><span>Variable · field</span><span>Source table</span><span>Allocation weight</span><span class="r">Cols</span><span></span>
        </div>
        {#each groups as [g, defs]}
          {@const t = tally.get(g)}
          <div class="gh"><i style:background={colorOf(g)}></i><span class="gn">{g}</span><span class="mono">{t?.on ?? 0} / {t?.all ?? 0}</span></div>
          {#each defs as d (d.id)}
            {@const on = app.selected.includes(d.id)}
            {@const locked = needsKey(d) && !app.hasKey}
            {@const off = app.sourcesOff.includes(sourceOf(d))}
            {@const extra = app.extraColumns(d)}
            <div class="tr" class:on class:locked={locked || off}>
              <span><input class="check" type="checkbox" checked={on} onchange={() => app.toggle(d.id)} aria-label="Use {d.label}" /></span>
              <span class="v">
                <span class="vl">
                  {d.label}{#if locked}<span class="lockic" title="Needs a Census key"><Icon name="lock" size={12} /></span>{/if}{#if off}<span class="tag">source off</span>{/if}
                  {#if d.custom}<span class="tag">yours</span>{:else if d.derived?.length}<span class="tag">not additive</span>{/if}
                  {#if on && app.avail[d.id]?.flag}{@const a = app.avail[d.id]!}<span class="tag flag" class:skip={!a.level} title={a.detail}>{a.flag}</span>{/if}
                </span>
                <span class="mono cols">{d.columns.map((c) => c.name).join(', ')}{#if extra.length}<span class="ex">&nbsp;+ {extra.join(' · ')}</span>{/if}</span>
              </span>
              <span class="src mono" title="{DATASET[shown(d).dataset]} {shown(d).table}{shown(d) !== d ? ` in ${app.year}: ACS block groups split by ${app.census} counts` : ''}">{DATASET[shown(d).dataset]} {shown(d).table}</span>
              <span class="wt">{weightText(shown(d))}{#if on && app.avail[d.id]?.coarse && app.avail[d.id]?.level}{@const l = app.avail[d.id]!.level}<span class="from"> · from {l === 'county' ? 'counties' : `${l}s`}</span>{/if}</span>
              <span class="r mono">{d.columns.length + extra.length}</span>
              <span class="act">
                {#if canEdit(d)}<button class="mini" type="button" title="Edit in the builder: lines, grouping, weight" aria-label="Edit {d.label}" onclick={() => app.openBuilder(d)}><Icon name="sliders" size={14} /></button>
                {:else if d.custom}<button class="mini" type="button" title="Delete" aria-label="Delete {d.label}" onclick={() => app.removeCustom(d.id)}><Icon name="trash" size={14} /></button>{/if}
              </span>
            </div>
          {/each}
        {:else}
          <div class="empty">Nothing matches “{q}”. <button class="linkbtn" type="button" onclick={() => app.openBuilder(null)}>Build it from a Census table</button></div>
        {/each}
      </div>
    </div>
  </main>

  <aside>
    <div class="body scroll">
      <div class="selh">
        <h2>Selection</h2>
        <span class="mono"><b>{app.columnCount}</b> columns</span>
      </div>
      <ul class="bars">
        {#each groupOrder as g (g)}
          {@const t = tally.get(g)}
          {#if t && t.all}
            <li>
              <span class="bt"><span>{g}</span><span class="mono">{t.on}</span></span>
              <span class="bar"><span style:width="{(100 * t.on) / t.all}%" style:background={colorOf(g)}></span></span>
            </li>
          {/if}
        {/each}
      </ul>

      <section>
        <h3 class="eyebrow">Column naming</h3>
        <div class="namerow">
          <label class="fld">Prefix<input class="input mono sm" placeholder="none" maxlength="6" bind:value={app.naming.prefix} /></label>
          <label class="fld">Suffix<input class="input mono sm" placeholder="e.g. _24" maxlength="6" bind:value={app.naming.suffix} /></label>
        </div>
        <div class="pv mono"><Icon name="eye" size={14} />{preview || '–'}</div>
      </section>

      {#if groupings.length}
        <section>
          <h3 class="eyebrow">Groupings</h3>
          <ul class="grp">
            {#each groupings as d (d.id)}
              <li>
                <span class="gl">{d.label}<span class="chips mono">{#each d.columns as c}<span>{chip(c.label)}</span>{/each}</span></span>
                <button class="btn sm outline" type="button" onclick={() => app.openBuilder(d)}>Edit</button>
              </li>
            {/each}
          </ul>
        </section>
      {/if}

      <section>
        <h3 class="eyebrow">Options</h3>
        <div class="opts">
          <label><input class="check" type="checkbox" bind:checked={app.naming.shpSafe} /><span class="ol">Keep names Shapefile-safe<small>10 characters or fewer, upper case</small></span></label>
          <label><input class="check" type="checkbox" bind:checked={app.options.moe} /><span class="ol">Add margins of error<small>ACS columns only, approximated after apportionment</small></span></label>
          <label><input class="check" type="checkbox" bind:checked={app.options.integerize} /><span class="ol">Integerize counts<small>Bucket rounding that keeps county totals</small></span></label>
          <label class:dis={!app.pepYear}><input class="check" type="checkbox" bind:checked={app.options.pep} disabled={!app.pepYear} /><span class="ol">Scale to {app.year} with Population Estimates<small>{app.pepYear ? `${app.census} block counts × county growth to July ${app.pepYear}; needs a key` : app.year <= app.census ? `Not needed: the counts are from the ${app.census} census` : `No estimates bring ${app.census} counts to ${app.year}`}</small></span></label>
        </div>
      </section>

      {#if hasProblems}
      <section>
        <h3 class="eyebrow">Checks</h3>
        {#if app.duplicateColumns.length}
          <div class="alert bad"><Icon name="alert" />Two variables write the same column: {app.duplicateColumns.join(', ')}. Rename one in the builder or drop it.</div>
        {/if}
        {#if longNames.length && !app.naming.shpSafe}
          <div class="ck"><span class="warn"><Icon name="alert" size={15} /></span><span>{longNames.length} names are longer than 10 characters and will be shortened in shapefiles only<small class="mono">{longNames.slice(0, 4).join(', ')}{longNames.length > 4 ? '…' : ''}</small><button class="linkbtn" type="button" onclick={() => (app.naming.shpSafe = true)}>Make all names Shapefile-safe</button></span></div>
        {/if}
        {#if app.blocked.length}
          <div class="ck"><span class="warn"><Icon name="key" size={15} /></span><span>{app.blocked.length} selected variables need a Census key and will be skipped</span></div>
        {/if}
        {#if skipped.length}
          <div class="ck"><span class="bad"><Icon name="alert" size={15} /></span><span>{skipped.length} selected {skipped.length === 1 ? 'variable is' : 'variables are'} not available in {app.year} and will be skipped
            {#each skipped as { d, a }}<small title={a.detail}>{d.label}: {a.flag}</small>{/each}</span></div>
        {/if}
        {#if coarse.length}
          <div class="ck"><span class="warn"><Icon name="alert" size={15} /></span><span>{coarse.length} selected {coarse.length === 1 ? 'variable is' : 'variables are'} published only for larger areas in {app.year}, and split to blocks from there
            {#each coarse as { d, a }}<small title={a.detail}>{d.label}: {a.source}, {a.flag}</small>{/each}</span></div>
        {/if}
      </section>
      {/if}
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={() => app.go('sources')}>Back</button>
      <button class="btn primary" type="button" disabled={!app.chosen.length || app.duplicateColumns.length > 0} onclick={() => app.go('review')}>
        {app.stale ? `Compute ${app.columnCount} columns` : 'Review results'}<Icon name="arrow" size={15} />
      </button>
    </div>
  </aside>
</div>

<style>
  .namerow {
    display: grid;
    grid-template-columns: 1fr 1fr;
    gap: 10px;
  }
  .fld {
    display: flex;
    flex-direction: column;
    gap: 5px;
    font-size: 12px;
    color: var(--muted);
  }
  .pv {
    display: flex;
    align-items: center;
    gap: 8px;
    font-size: 11.5px;
    color: var(--muted2);
    overflow: hidden;
    white-space: nowrap;
    text-overflow: ellipsis;
  }
  .grp {
    list-style: none;
    margin: 0;
    padding: 0;
    display: flex;
    flex-direction: column;
  }
  .grp li {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 8px 0;
  }
  .gl {
    flex: 1;
    min-width: 0;
    display: flex;
    flex-direction: column;
    gap: 5px;
    font-size: 13px;
  }
  .chips {
    display: flex;
    flex-wrap: wrap;
    gap: 4px;
    font-size: 11.5px;
    color: var(--muted);
  }
  .chips span {
    padding: 1px 6px;
    border-radius: 5px;
    background: var(--raised);
  }
  .btn.outline {
    border: 1px solid var(--line3);
    background: transparent;
    color: var(--muted);
  }
  .opts {
    display: flex;
    flex-direction: column;
  }
  .opts label {
    display: flex;
    align-items: flex-start;
    gap: 10px;
    padding: 8px 0;
    cursor: pointer;
  }
  .opts label.dis {
    opacity: 0.55;
    cursor: default;
  }
  .opts .check {
    margin-top: 2px;
  }
  .ol {
    flex: 1;
    min-width: 0;
    display: flex;
    flex-direction: column;
    gap: 2px;
    font-size: 13px;
  }
  .ol small {
    font-size: 12px;
    color: var(--muted2);
  }
  .selh {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 12px;
  }
  .selh .mono {
    font-size: 13px;
    color: var(--muted);
  }
  .selh b {
    font-size: 22px;
    font-weight: 500;
    color: var(--text);
  }
  .bars {
    list-style: none;
    margin: 0;
    padding: 0;
    display: flex;
    flex-direction: column;
    gap: 14px;
  }
  .bars li {
    display: flex;
    flex-direction: column;
    gap: 6px;
  }
  .bt {
    display: flex;
    justify-content: space-between;
    font-size: 12.5px;
    color: var(--muted);
  }
  .bt .mono {
    color: var(--muted2);
  }
  .bar {
    height: 4px;
    border-radius: 4px;
    background: var(--line2);
    overflow: hidden;
  }
  .bar span {
    display: block;
    height: 100%;
    border-radius: 4px;
    transition: width 0.3s;
  }
  .custom {
    align-self: flex-start;
    border-radius: 999px;
  }
  .tag {
    display: inline-flex;
    align-items: center;
    gap: 3px;
    padding: 1px 7px;
    border-radius: 999px;
    font-size: 11px;
    font-weight: 400;
    background: var(--accent-soft);
    color: var(--link);
    white-space: nowrap;
  }
  .wt .from {
    color: var(--warn-text);
  }
  .tag.flag {
    background: var(--warn-bg);
    color: var(--warn-text);
  }
  .tag.flag.skip {
    background: var(--bad-bg);
    color: var(--bad);
  }
  .bad {
    color: var(--bad);
  }
  .lockic {
    display: inline-flex;
    color: var(--warn);
  }
  .wt {
    font-size: 12px;
    color: var(--muted2);
  }
  .ex {
    color: var(--faint);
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
    max-width: 1040px;
    margin: 0 auto;
    padding: 28px 32px 48px;
    display: flex;
    flex-direction: column;
    gap: 18px;
  }
  .top {
    display: flex;
    flex-direction: column;
    gap: 16px;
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
    font-size: 15px;
    font-weight: 600;
  }
  .lead {
    margin: 0;
    font-size: 13.5px;
    color: var(--muted2);
    line-height: 1.5;
    max-width: 720px;
  }
  .tools {
    display: flex;
    flex-wrap: wrap;
    gap: 10px;
    align-items: center;
  }
  .search {
    flex: 1 1 260px;
    display: flex;
    align-items: center;
    gap: 8px;
    height: 36px;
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
    border: 0;
    outline: none;
    background: transparent;
    color: var(--text);
    font-size: 13.5px;
  }
  .presets {
    display: flex;
    gap: 6px;
    flex-wrap: wrap;
  }
  .presets button {
    height: 30px;
    padding: 0 11px;
    border: 1px solid var(--line3);
    border-radius: 999px;
    background: transparent;
    color: var(--muted);
    font-size: 12.5px;
  }
  .presets button.on {
    border-color: var(--accent);
    color: var(--link);
    background: var(--accent-soft);
  }
  .table {
    overflow: hidden;
  }
  .th,
  .tr {
    display: grid;
    grid-template-columns: 20px minmax(0, 1.6fr) minmax(0, 1.2fr) minmax(0, 1fr) 40px 32px;
    gap: 12px;
    align-items: center;
    padding: 7px 16px;
  }
  .th {
    padding-top: 12px;
    padding-bottom: 12px;
    font-size: 11px;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    color: var(--faint);
    background: var(--bg);
  }
  .gh {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 14px 16px 8px;
    border-top: 1px solid var(--line);
  }
  .gh i {
    width: 8px;
    height: 8px;
    border-radius: 2px;
    flex: none;
  }
  .gh .gn {
    flex: 1;
    font-size: 12px;
    font-weight: 600;
    letter-spacing: 0.04em;
    text-transform: uppercase;
    color: var(--muted);
  }
  .gh .mono {
    font-size: 11px;
    color: var(--faint);
  }
  .tr {
    font-size: 13.5px;
  }
  .tr.locked .v,
  .tr.locked .src {
    opacity: 0.6;
  }
  .v {
    display: flex;
    flex-direction: column;
    gap: 3px;
    min-width: 0;
  }
  .vl {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 4px 8px;
  }
  .cols {
    font-size: 11.5px;
    color: var(--muted2);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .src {
    min-width: 0;
    font-size: 11.5px;
    color: var(--muted);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .r {
    text-align: right;
    color: var(--muted);
  }
  .act {
    display: flex;
    gap: 2px;
    justify-content: flex-end;
  }
  .mini {
    width: 28px;
    height: 28px;
    display: grid;
    place-items: center;
    border: 0;
    border-radius: 7px;
    background: transparent;
    color: var(--faint);
  }
  .mini:hover {
    background: var(--raised);
    color: var(--text);
  }
  .empty {
    padding: 28px;
    text-align: center;
    color: var(--muted2);
  }
  .linkbtn {
    border: 0;
    padding: 0;
    background: none;
    color: var(--link);
    text-decoration: underline;
    text-underline-offset: 3px;
  }
  aside {
    flex: 1 1 400px;
    max-width: 400px;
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
  section {
    display: flex;
    flex-direction: column;
    gap: 10px;
  }
  .ck {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    font-size: 13px;
  }
  .ck > span:last-child {
    display: flex;
    flex-direction: column;
    gap: 2px;
  }
  .ck small {
    font-size: 11px;
    color: var(--faint);
  }
  .warn {
    color: var(--warn);
  }
  .footer {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 22px;
    border-top: 1px solid var(--line);
  }
  @media (max-width: 860px) {
    .th,
    .tr {
      grid-template-columns: 28px minmax(0, 1fr) 44px 64px;
    }
    .th span:nth-child(3),
    .th span:nth-child(4),
    .tr > span:nth-child(3),
    .tr > span:nth-child(4) {
      display: none;
    }
  }
</style>
