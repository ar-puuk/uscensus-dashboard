<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import { app, needsKey, sourceOf } from '../lib/state.svelte'
  import { PRESETS } from '../lib/catalog'
  import type { VariableDef, Weight } from '../lib/types'

  let q = $state('')
  const DATASET: Record<VariableDef['dataset'], string> = { acs5: 'ACS 5-yr', dec2020: 'Dec 2020', tiger: 'TIGERweb', nces: 'NCES' }
  const WEIGHTS: { id: Weight; label: string }[] = [
    { id: 'households', label: 'Households' },
    { id: 'population', label: 'Population' },
    { id: 'housing', label: 'Housing units' },
    { id: 'area', label: 'Land area' },
  ]

  const match = (d: VariableDef) => {
    const s = q.trim().toLowerCase()
    if (!s) return true
    return [d.label, d.table, d.group, ...d.columns.map((c) => c.name + ' ' + c.label)].join(' ').toLowerCase().includes(s)
  }
  const groups = $derived.by(() => {
    const out = new Map<string, VariableDef[]>()
    for (const d of app.allDefs) {
      if (!match(d)) continue
      const g = d.custom ? 'My variables' : d.group
      out.set(g, [...(out.get(g) ?? []), d])
    }
    return [...out]
  })
  const chosenDefs = $derived(app.selected.map((id) => app.allDefs.find((d) => d.id === id)).filter((d): d is VariableDef => !!d))
  const allNames = $derived(app.chosen.flatMap((d) => [...d.columns.map((c) => c.name), ...app.extraColumns(d)]))
  const longNames = $derived(allNames.filter((n) => n.length > 10))
  const preview = $derived(allNames.slice(0, 3).join(' · ') + (allNames.length > 3 ? ' …' : ''))
  const groupings = $derived(chosenDefs.filter((d) => d.recipe && d.columns.length > 1))
  const summary = (d: VariableDef) => d.columns.map((c) => c.label.replace(/^(Income|Households?) /, '').replace(/ or more/, '+')).join(' · ')
  const presetActive = (ids: string[]) => ids.length === app.selected.filter((s) => !app.mine.some((m) => m.id === s)).length && ids.every((i) => app.selected.includes(i))
  const weightOf = (d: VariableDef) => app.weights[d.id] ?? d.weight
  const canEdit = (d: VariableDef) => d.dataset === 'acs5' || d.dataset === 'dec2020'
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
            <input type="search" placeholder="Search variables, tables or fields" bind:value={q} />
          </label>
          <div class="presets">
            {#each Object.entries(PRESETS) as [name, ids]}
              <button type="button" class:on={presetActive(ids)} onclick={() => app.applyPreset(name)}>{name}</button>
            {/each}
          </div>
          <button class="btn primary sm" type="button" onclick={() => app.openBuilder(null)}><Icon name="plus" size={14} />Custom variable</button>
        </div>
      </div>

      {#if !app.hasKey}
        <div class="alert warn">
          <Icon name="key" size={16} />
          <span>No Census key: ACS and Decennial rows are skipped, and population and dwelling units come from 2020 block counts instead. <button class="linkbtn" type="button" onclick={() => app.go('sources')}>Add a key</button></span>
        </div>
      {/if}

      <div class="card table">
        <div class="th">
          <span></span><span>Variable · fields</span><span>Source table</span><span>Split by</span><span class="r">Cols</span><span></span>
        </div>
        {#each groups as [g, defs]}
          <div class="gh">{g}<span class="mono">{defs.filter((d) => app.selected.includes(d.id)).length}/{defs.length}</span></div>
          {#each defs as d (d.id)}
            {@const on = app.selected.includes(d.id)}
            {@const locked = needsKey(d) && !app.hasKey}
            {@const off = app.sourcesOff.includes(sourceOf(d))}
            {@const extra = app.extraColumns(d)}
            <div class="tr" class:on class:locked={locked || off}>
              <span><input class="check" type="checkbox" checked={on} onchange={() => app.toggle(d.id)} aria-label="Use {d.label}" /></span>
              <span class="v">
                <span class="vl">
                  {d.label}{#if locked}<span class="badge warn"><Icon name="lock" size={11} />key</span>{/if}{#if off}<span class="badge">source off</span>{/if}
                  {#if d.derived?.length}<span class="badge accent">index</span>{/if}
                </span>
                <span class="mono cols">{d.columns.map((c) => c.name).join(' · ')}{#if extra.length}<span class="ex">&nbsp;+ {extra.join(' · ')}</span>{/if}</span>
              </span>
              <span class="src"><span class="badge">{DATASET[d.dataset]}</span><span class="mono">{d.table}</span></span>
              <span>
                {#if d.dataset === 'acs5'}
                  <select class="select sm" value={weightOf(d)} onchange={(e) => (app.weights = { ...app.weights, [d.id]: e.currentTarget.value as Weight })} aria-label="Weight for {d.label}">
                    {#each WEIGHTS as w}<option value={w.id}>{w.label}</option>{/each}
                  </select>
                {:else}
                  <span class="exact">{d.dataset === 'nces' ? 'School points' : 'Exact (blocks)'}</span>
                {/if}
              </span>
              <span class="r mono">{d.columns.length + extra.length}</span>
              <span class="act">
                {#if canEdit(d)}<button class="mini" type="button" title="Open in builder" onclick={() => app.openBuilder(d)}><Icon name="edit" size={14} /></button>{/if}
                {#if d.custom}<button class="mini" type="button" title="Delete" onclick={() => app.removeCustom(d.id)}><Icon name="trash" size={14} /></button>{/if}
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
      <div class="sec">
        <h2>Selection</h2>
        <p class="lead"><b class="num">{app.columnCount}</b> columns from {app.chosen.length} variables</p>
      </div>
      <ul class="basket">
        {#each chosenDefs as d (d.id)}
          {@const locked = needsKey(d) && !app.hasKey}
          <li class:locked>
            <span class="bl">{d.label}<small class="mono">{locked ? (d.id === 'pop' || d.id === 'du' ? 'from 2020 block counts' : 'skipped: needs key') : d.columns.map((c) => c.name).join(', ')}</small></span>
            <button class="mini" type="button" aria-label="Remove {d.label}" onclick={() => app.toggle(d.id, false)}><Icon name="x" size={13} /></button>
          </li>
        {:else}
          <li class="none">Pick variables from the catalog or a preset.</li>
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
                <span class="gl">{d.label}<small>{summary(d)}</small></span>
                <button class="btn sm ghost" type="button" onclick={() => app.openBuilder(d)}>Edit</button>
              </li>
            {/each}
          </ul>
        </section>
      {/if}

      <section>
        <h3 class="eyebrow">Options</h3>
        <ul class="opts">
          <li>
            <span class="ol">Shapefile-safe names<small>10 characters or fewer, upper case, everywhere</small></span>
            <button type="button" class="switch" role="switch" aria-checked={app.naming.shpSafe} aria-label="Shapefile-safe names" onclick={() => (app.naming.shpSafe = !app.naming.shpSafe)}><span></span></button>
          </li>
          <li>
            <span class="ol">Add margins of error<small>ACS columns only, approximated after apportionment</small></span>
            <button type="button" class="switch" role="switch" aria-checked={app.options.moe} aria-label="Add margins of error" onclick={() => (app.options.moe = !app.options.moe)}><span></span></button>
          </li>
          <li>
            <span class="ol">Integerize counts<small>Bucket rounding that keeps the regional totals</small></span>
            <button type="button" class="switch" role="switch" aria-checked={app.options.integerize} aria-label="Integerize counts" onclick={() => (app.options.integerize = !app.options.integerize)}><span></span></button>
          </li>
          <li>
            <span class="ol">Scale to {app.year} with Population Estimates<small>{app.year > 2020 ? '2020 block counts × county growth; needs a key' : 'Not needed for 2020 and earlier'}</small></span>
            <button type="button" class="switch" role="switch" aria-checked={app.options.pep} aria-label="Scale with Population Estimates" disabled={app.year <= 2020} onclick={() => (app.options.pep = !app.options.pep)}><span></span></button>
          </li>
        </ul>
      </section>

      <section>
        <h3 class="eyebrow">Checks</h3>
        {#if app.duplicateColumns.length}
          <div class="alert bad"><Icon name="alert" />Two variables write the same column: {app.duplicateColumns.join(', ')}. Rename one in the builder or drop it.</div>
        {:else}
          <div class="ck"><span class="ok"><Icon name="check" size={15} /></span>Column names are unique</div>
        {/if}
        {#if longNames.length}
          <div class="ck"><span class="warn"><Icon name="alert" size={15} /></span><span>{longNames.length} names are longer than 10 characters and will be shortened in shapefiles only<small class="mono">{longNames.slice(0, 4).join(', ')}{longNames.length > 4 ? '…' : ''}</small><button class="linkbtn" type="button" onclick={() => (app.naming.shpSafe = true)}>Make all names Shapefile-safe</button></span></div>
        {:else}
          <div class="ck"><span class="ok"><Icon name="check" size={15} /></span>All names fit shapefiles (10 characters)</div>
        {/if}
        {#if app.blocked.length}
          <div class="ck"><span class="warn"><Icon name="key" size={15} /></span><span>{app.blocked.length} selected variables need a Census key and will be skipped</span></div>
        {/if}
      </section>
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
  .grp,
  .opts {
    list-style: none;
    margin: 0;
    padding: 0;
    display: flex;
    flex-direction: column;
    border: 1px solid var(--line);
    border-radius: 10px;
  }
  .grp li,
  .opts li {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 10px 12px;
    border-bottom: 1px solid var(--line);
  }
  .grp li:last-child,
  .opts li:last-child {
    border-bottom: 0;
  }
  .gl,
  .ol {
    flex: 1;
    min-width: 0;
    display: flex;
    flex-direction: column;
    gap: 2px;
    font-size: 13px;
  }
  .gl small,
  .ol small {
    font-size: 11.5px;
    color: var(--muted2);
  }
  .gl small {
    font-family: var(--mono);
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .switch:disabled {
    opacity: 0.45;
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
    grid-template-columns: 28px minmax(0, 2.6fr) minmax(0, 1.2fr) 150px 44px 64px;
    gap: 12px;
    align-items: center;
    padding: 10px 16px;
  }
  .th {
    font-size: 11px;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    color: var(--faint);
    border-bottom: 1px solid var(--line);
  }
  .gh {
    display: flex;
    justify-content: space-between;
    padding: 14px 16px 6px;
    font-size: 11px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--faint);
    background: var(--panel);
    border-bottom: 1px solid var(--line);
  }
  .tr {
    border-bottom: 1px solid var(--line);
    font-size: 13px;
  }
  .tr.on {
    background: color-mix(in srgb, var(--accent) 5%, transparent);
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
    gap: 8px;
    font-weight: 500;
  }
  .cols {
    font-size: 11.5px;
    color: var(--muted2);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .src {
    display: flex;
    align-items: center;
    gap: 8px;
    min-width: 0;
    font-size: 12px;
    color: var(--muted);
  }
  .src .mono {
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .exact {
    font-size: 12px;
    color: var(--faint);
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
    flex: 1 1 320px;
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
  .lead b {
    color: var(--text);
    font-size: 15px;
  }
  .basket {
    list-style: none;
    margin: 0;
    padding: 0;
    border: 1px solid var(--line);
    border-radius: 12px;
  }
  .basket li {
    display: flex;
    align-items: center;
    gap: 8px;
    padding: 9px 8px 9px 12px;
    border-bottom: 1px solid var(--line);
  }
  .basket li:last-child {
    border-bottom: 0;
  }
  .basket li.locked .bl {
    opacity: 0.6;
  }
  .basket li.none {
    color: var(--faint);
    font-size: 13px;
    padding: 14px;
  }
  .bl {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 2px;
    font-size: 13px;
    min-width: 0;
  }
  .bl small {
    font-size: 11px;
    color: var(--faint);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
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
  .ok {
    color: var(--ok);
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
