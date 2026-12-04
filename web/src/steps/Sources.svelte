<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import { app, fmtNum, sourceOf, type SourceId } from '../lib/state.svelte'
  import { KEY_SIGNUP } from '../lib/census'
  import { NCES_YEARS, pointLayerYear, schoolYearFor, schoolYearLabel } from '../lib/nces'
  import type { Allocation } from '../lib/types'

  const years = $derived(Array.from({ length: app.latestYear - 2013 + 1 }, (_, i) => 2013 + i))
  const range = (a: number, b: number) => Array.from({ length: b - a + 1 }, (_, i) => a + i)
  let showKey = $state(false)

  /** Selected definitions per source switch (whether or not the switch is on). */
  const selectedBySource = $derived.by(() => {
    const m = new Map<SourceId, number>()
    for (const id of app.selected) {
      const d = app.allDefs.find((x) => x.id === id)
      if (d) m.set(sourceOf(d), (m.get(sourceOf(d)) ?? 0) + 1)
    }
    return m
  })

  interface Row {
    name: string
    geo: string
    avail: number[]
    used: number | null
    /** Switchable source id, 'pep' for the Population Estimates option, or null for planned rows. */
    id: SourceId | 'pep' | null
    reason?: string
  }
  const groups = $derived.by((): { name: string; rows: Row[] }[] => {
    const y = app.year
    const pepOn = app.options.pep && y > 2020
    return [
      {
        name: 'Core',
        rows: [
          { name: 'ACS 5-year', geo: 'block group', avail: range(2013, app.latestYear), used: Math.min(y, app.latestYear), id: 'acs5' },
          { name: 'Decennial 2020', geo: 'block · DHC', avail: [2020], used: 2020, id: 'dec2020' },
          { name: 'Pop. Estimates', geo: 'county control', avail: range(2021, app.latestYear), used: pepOn ? Math.min(y, app.latestYear) : null, id: 'pep' },
          { name: 'Decennial 2010', geo: 'block · SF1', avail: [2010], used: null, id: null, reason: '2010 blocks need their own crosswalk to 2020 zones' },
        ],
      },
      {
        name: 'Jobs & commute',
        rows: [
          { name: 'LODES 8', geo: '2020 blocks', avail: range(2013, Math.min(app.latestYear, 2023)), used: null, id: null, reason: 'LEHD’s file server blocks browser downloads; needs a relay' },
          { name: 'Business Patterns', geo: 'county · ZIP', avail: range(2013, Math.min(app.latestYear, 2023)), used: null, id: null, reason: 'Planned' },
          { name: 'CTPP', geo: 'tract · own key', avail: [2016, 2021].filter((x) => x >= 2013), used: null, id: null, reason: 'Needs a separate AASHTO key; planned' },
        ],
      },
      {
        name: 'Education',
        rows: [
          { name: 'NCES CCD', geo: 'public school', avail: NCES_YEARS.filter((x) => x <= app.latestYear + 1), used: schoolYearFor(y), id: 'nces-public' },
          { name: 'NCES PSS', geo: 'private school', avail: [2016, 2018, 2020, 2022, 2024], used: pointLayerYear('private', y), id: 'nces-private' },
          { name: 'IPEDS', geo: 'campus', avail: range(2021, app.latestYear + 1), used: pointLayerYear('college', y), id: 'nces-college' },
        ],
      },
      {
        name: 'Equity',
        rows: [
          { name: 'EJScreen method', geo: 'recomputed from ACS', avail: range(2013, app.latestYear), used: Math.min(y, app.latestYear), id: 'acs5', reason: 'Follows the ACS switch' },
          { name: 'CEJST 2.0', geo: 'tract · archived', avail: [2022, 2024], used: null, id: null, reason: 'Archived after 2025; frozen copy not bundled yet' },
          { name: 'EJScreen 2.3', geo: 'block group · archived', avail: range(2015, 2024), used: null, id: null, reason: 'Archived after 2025; frozen copy not bundled yet' },
          { name: 'USDOT ETC', geo: 'tract · archived', avail: [2023], used: null, id: null, reason: 'Archived; planned' },
        ],
      },
    ]
  })

  const isOn = (r: Row) => (r.id === null ? false : r.id === 'pep' ? app.options.pep : !app.sourcesOff.includes(r.id))
  function toggle(r: Row) {
    if (r.id === null) return
    if (r.id === 'pep') app.options.pep = !app.options.pep
    else if (app.sourcesOff.includes(r.id)) app.sourcesOff = app.sourcesOff.filter((x) => x !== r.id)
    else app.sourcesOff = [...app.sourcesOff, r.id]
  }

  const keyLabel = $derived({ none: 'Not set', unverified: 'Not verified', checking: 'Checking…', ok: 'Verified', bad: 'Not accepted' }[app.keyState])

  const ALLOC: { id: Allocation | 'dasy'; name: string; text: string; flow: string; badge?: string; disabled?: boolean }[] = [
    { id: 'block', name: 'Block-weighted', badge: 'Recommended', text: 'Block-group estimates are split to 2020 blocks by each variable’s weight, and each block joins the zone that holds its internal point.', flow: 'BG → block point → zone' },
    { id: 'area', name: 'Area-weighted', text: 'Split by the share of block-group area inside each zone. Simple, but spreads people into parks, lakes and industrial land.', flow: 'BG polygon ∩ zone' },
    { id: 'dasy', name: 'Dasymetric', badge: 'Planned', text: 'Block weights refined with NLCD developed land, for zones that split large rural blocks.', flow: 'block × land cover → zone', disabled: true },
  ]

  // What a run will request, for the counties the zones cover.
  const nCounties = $derived(app.geo?.counties.length ?? 0)
  const chosen = $derived(app.chosen)
  const acsDefs = $derived(chosen.filter((d) => d.dataset === 'acs5'))
  const decDefs = $derived(chosen.filter((d) => d.dataset === 'dec2020'))
  const varCount = (ds: typeof chosen) => new Set(ds.flatMap((d) => d.columns.flatMap((c) => c.terms.map((t) => t.v)))).size
  const reqs = (ds: typeof chosen) => nCounties * Math.max(1, Math.ceil(varCount(ds) / 48))
  const tables = (ds: typeof chosen) => new Set(ds.map((d) => d.table)).size
  const ncesOn = (id: SourceId) => chosen.some((d) => sourceOf(d) === id)
  const where = $derived(app.geo ? `${[...new Set(app.geo.counties.map((c) => c.state))].length > 1 ? 'several states' : ''}${nCounties} ${nCounties === 1 ? 'county' : 'counties'}` : 'counties pending')
</script>

<div class="wrap">
  <main class="scroll">
    <div class="inner">
      <div class="sec">
        <h1>Year & sources</h1>
        <p class="lead">Pick a target year. Each source uses that year, or the nearest earlier release.</p>
      </div>
      <div class="years" role="radiogroup" aria-label="Target year">
        {#each years as y}
          <button type="button" role="radio" aria-checked={app.year === y} class:on={app.year === y} onclick={() => (app.year = y)}>{y}</button>
        {/each}
      </div>

      <section class="card matrix-card">
        <div class="mh">
          <h2>Sources and releases</h2>
          <div class="lg">
            <span><i class="c exact"></i>Exact year</span>
            <span><i class="c near"></i>Nearest release used</span>
            <span><i class="c av"></i>Published</span>
          </div>
        </div>
        <div class="mx scroll" style:--n={years.length}>
          <span></span><span></span>
          {#each years as y}<span class="yh mono" class:cur={y === app.year}>{String(y).slice(2)}</span>{/each}
          {#each groups as g}
            <span class="gh">{g.name}</span>
            {#each g.rows as r}
              {@const on = isOn(r)}
              <button
                type="button"
                class="switch"
                role="switch"
                aria-checked={on}
                aria-label="Use {r.name}"
                disabled={r.id === null || (r.reason === 'Follows the ACS switch')}
                title={r.reason ?? ''}
                onclick={() => toggle(r)}><span></span></button>
              <span class="rn" class:off={!on}>
                <span>{r.name}{#if r.id && r.id !== 'pep' && selectedBySource.get(r.id)}<b class="mono">{selectedBySource.get(r.id)}</b>{/if}</span>
                <small class="mono" title={r.reason ?? ''}>{r.id === null ? r.reason : r.geo}</small>
              </span>
              {#each years as y}
                <span
                  class="c"
                  class:exact={on && r.used === y && y === app.year}
                  class:near={on && r.used === y && y !== app.year}
                  class:av={r.avail.includes(y) && !(on && r.used === y)}
                  class:dim={!on}
                ></span>
              {/each}
            {/each}
          {/each}
        </div>
      </section>
      <p class="fine">
        ACS {app.year} is the {app.year - 4}–{app.year} five-year release. NCES school years are named by their spring ({schoolYearLabel(schoolYearFor(app.year))} for
        {app.year}). Population Estimates scale 2020 block counts to the target year by county growth. Switching a source off skips its variables without
        unselecting them.
      </p>

      <section class="alloc">
        <h2>Allocation to zones</h2>
        <div class="acards" role="radiogroup" aria-label="Allocation method">
          {#each ALLOC as a}
            <button
              type="button"
              role="radio"
              class="acard card"
              aria-checked={app.options.allocation === a.id}
              class:on={app.options.allocation === a.id}
              disabled={a.disabled}
              onclick={() => !a.disabled && (app.options.allocation = a.id as Allocation)}
            >
              <span class="at">{a.name}{#if a.badge}<span class="badge" class:accent={a.badge === 'Recommended'}>{a.badge}</span>{/if}</span>
              <span class="ad">{a.text}</span>
              <span class="af mono">{a.flow}</span>
            </button>
          {/each}
        </div>
        <p class="fine">Applies to ACS block-group estimates. Decennial and TIGERweb counts are exact block counts either way; schools are points.</p>
      </section>

      <div class="keys">
        <section class="card keycard" class:ok={app.keyState === 'ok'} class:bad={app.keyState === 'bad'}>
          <div class="kh">
            <span class="ki"><Icon name="key" size={16} /></span>
            <span class="kt">Census API key<small>{app.blocked.length ? `${app.blocked.length} of your variables need it` : 'ACS, Decennial and Population Estimates'}</small></span>
            <span class="badge" class:ok={app.keyState === 'ok'} class:bad={app.keyState === 'bad'} class:warn={app.keyState === 'none'}>{keyLabel}</span>
          </div>
          <p>The Census API refuses requests without a key. It is free, and it is sent only to api.census.gov.</p>
          <div class="krow">
            <input
              class="input mono"
              type={showKey ? 'text' : 'password'}
              placeholder="40-character key"
              autocomplete="off"
              spellcheck="false"
              value={app.key}
              oninput={(e) => app.setKey(e.currentTarget.value)}
              onkeydown={(e) => e.key === 'Enter' && app.checkKey()}
            />
            <button class="btn icon" type="button" aria-label={showKey ? 'Hide key' : 'Show key'} onclick={() => (showKey = !showKey)}><Icon name="eye" size={15} /></button>
            <button class="btn" type="button" onclick={() => app.checkKey()} disabled={!app.key.trim() || app.keyState === 'checking'}>Verify</button>
          </div>
          {#if app.keyState === 'bad'}
            <div class="alert bad"><Icon name="alert" />The Census API did not accept this key. Keys are 40 letters and numbers, and need activating from the email Census sends.</div>
          {/if}
          <div class="kfoot">
            <label class="rem"><input class="check" type="checkbox" bind:checked={app.rememberKey} />Remember on this device</label>
            <a href={KEY_SIGNUP} target="_blank" rel="noreferrer">Request a free key <Icon name="ext" size={13} /></a>
          </div>
          {#if !app.hasKey}
            <div class="alert info"><Icon name="info" />No key? Population and housing units (2020 block counts) and NCES layers still run. ACS and Decennial tables are skipped.</div>
          {/if}
        </section>
        <section class="card keycard planned">
          <div class="kh">
            <span class="ki"><Icon name="key" size={15} /></span>
            <span class="kt">CTPP API key<small>Optional</small></span>
            <span class="badge">Planned</span>
          </div>
          <p>Only needed for CTPP 2017–2021 commute tables, which AASHTO issues separately from the Census key. CTPP tables are not wired in yet.</p>
          <div class="krow">
            <input class="input mono" type="password" placeholder="CTPP key" disabled />
            <button class="btn" type="button" disabled>Verify</button>
          </div>
        </section>
      </div>
    </div>
  </main>

  <aside>
    <div class="body scroll">
      <div class="sec">
        <h2>Live requests <span class="badge">{where}</span></h2>
        <p class="lead">What the next run will fetch for the counties your zones cover.</p>
      </div>
      <ul class="reqs">
        <li class:off={!acsDefs.length}>
          <span class="rn2">ACS 5-year {Math.min(app.year, app.latestYear) - 4}–{Math.min(app.year, app.latestYear)}<small class="mono">api.census.gov · {tables(acsDefs)} {tables(acsDefs) === 1 ? 'table' : 'tables'} · {varCount(acsDefs)} lines{nCounties && acsDefs.length ? ` · ${reqs(acsDefs)} ${reqs(acsDefs) === 1 ? 'request' : 'requests'}` : ''}</small></span>
          {#if !acsDefs.length}<span class="badge">Not used</span>{:else if !app.hasKey}<span class="badge warn">Needs key</span>{:else}<span class="badge ok">Ready</span>{/if}
        </li>
        <li class:off={!decDefs.length}>
          <span class="rn2">Decennial 2020 DHC<small class="mono">api.census.gov · {tables(decDefs)} {tables(decDefs) === 1 ? 'table' : 'tables'} · block{nCounties && decDefs.length ? ` · ${reqs(decDefs)} ${reqs(decDefs) === 1 ? 'request' : 'requests'}` : ''}</small></span>
          {#if !decDefs.length}<span class="badge">Not used</span>{:else if !app.hasKey}<span class="badge warn">Needs key</span>{:else}<span class="badge ok">Ready</span>{/if}
        </li>
        <li class:off={!(app.options.pep && app.year > 2020)}>
          <span class="rn2">Population Estimates<small class="mono">api.census.gov · county totals</small></span>
          {#if !(app.options.pep && app.year > 2020)}<span class="badge">Off</span>{:else if !app.hasKey}<span class="badge warn">Needs key</span>{:else}<span class="badge ok">Ready</span>{/if}
        </li>
        <li>
          <span class="rn2">Block internal points<small class="mono">tigerweb.geo.census.gov · {app.geo ? `${fmtNum(app.geo.blocks)} points` : 'whole counties'}</small></span>
          {#if app.geo}<span class="badge ok">Fetched</span>{:else if app.geoBusy}<span class="badge">Reading…</span>{:else}<span class="badge ok">Ready</span>{/if}
        </li>
        {#if app.options.allocation === 'area' && acsDefs.length}
          <li>
            <span class="rn2">Block-group outlines<small class="mono">tigerweb.geo.census.gov · {nCounties || '–'} counties</small></span>
            <span class="badge ok">Ready</span>
          </li>
        {/if}
        <li class:off={!ncesOn('nces-public') && !ncesOn('nces-private') && !ncesOn('nces-college')}>
          <span class="rn2">CCD, PSS and IPEDS points<small class="mono">nces.ed.gov · ArcGIS REST · {[ncesOn('nces-public') && 'CCD', ncesOn('nces-private') && 'PSS', ncesOn('nces-college') && 'IPEDS'].filter(Boolean).join(', ') || 'none selected'}</small></span>
          {#if ncesOn('nces-public') || ncesOn('nces-private') || ncesOn('nces-college')}<span class="badge ok">Ready</span>{:else}<span class="badge">Not used</span>{/if}
        </li>
      </ul>
      <p class="fine">Responses are cached in this browser (without your key), so reruns and other years fetch only what changed.</p>
      <div class="alert info"><Icon name="info" size={15} /><span>LEHD’s file server blocks browser downloads, so LODES jobs will need a small relay. Nothing would be stored there.</span></div>
      <div class="alert info"><Icon name="info" size={15} /><span>Everything is fetched live. The archived equity layers will be the one exception: small, frozen copies bundled with the app.</span></div>
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={() => app.go('zones')}>Back</button>
      <button class="btn primary" type="button" onclick={() => app.go('variables')}>Choose variables<Icon name="arrow" size={15} /></button>
    </div>
  </aside>
</div>

<style>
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
    padding: 28px 32px 48px;
    display: flex;
    flex-direction: column;
    gap: 20px;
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
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .lead {
    margin: 0;
    font-size: 13.5px;
    color: var(--muted2);
  }
  .years {
    display: flex;
    flex-wrap: wrap;
    gap: 6px;
  }
  .years button {
    height: 34px;
    min-width: 62px;
    padding: 0 12px;
    border: 1px solid var(--line3);
    border-radius: 9px;
    background: var(--card);
    color: var(--muted);
    font-family: var(--mono);
    font-size: 13px;
  }
  .years button.on {
    background: var(--accent);
    border-color: var(--accent);
    color: var(--on-accent);
    font-weight: 600;
  }
  .matrix-card {
    padding: 16px 18px 14px;
    display: flex;
    flex-direction: column;
    gap: 10px;
  }
  .mh {
    display: flex;
    justify-content: space-between;
    align-items: center;
    flex-wrap: wrap;
    gap: 10px;
  }
  .lg {
    display: flex;
    gap: 14px;
    font-size: 12px;
    color: var(--muted2);
  }
  .lg span {
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .lg .c {
    width: 14px;
    height: 12px;
  }
  .mx {
    display: grid;
    grid-template-columns: 34px 150px repeat(var(--n), minmax(16px, 1fr));
    gap: 4px;
    align-items: center;
    overflow-x: auto;
    padding-bottom: 2px;
  }
  .yh {
    font-size: 10.5px;
    text-align: center;
    padding: 3px 0;
    color: var(--faint);
    border-radius: 5px;
  }
  .yh.cur {
    background: var(--accent);
    color: var(--on-accent);
    font-weight: 600;
  }
  .gh {
    grid-column: 1 / -1;
    padding: 10px 0 2px;
    font-size: 10.5px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--faint);
  }
  .mx .switch {
    width: 30px;
  }
  .mx .switch:disabled {
    opacity: 0.45;
    cursor: not-allowed;
  }
  .rn {
    display: flex;
    flex-direction: column;
    gap: 1px;
    min-width: 0;
    font-size: 12.5px;
  }
  .rn > span {
    display: flex;
    gap: 6px;
    align-items: center;
  }
  .rn b {
    font-size: 10px;
    font-weight: 500;
    padding: 0 5px;
    border-radius: 999px;
    background: var(--accent-soft);
    color: var(--accent);
  }
  .rn small {
    font-size: 10.5px;
    color: var(--faint);
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .rn.off > span {
    color: var(--muted2);
  }
  .c {
    height: 18px;
    border-radius: 5px;
    box-shadow: inset 0 0 0 1px var(--line);
  }
  .c.av {
    background: color-mix(in srgb, var(--muted2) 26%, transparent);
    box-shadow: none;
  }
  .c.av.dim {
    opacity: 0.5;
  }
  .c.exact {
    background: var(--accent);
    box-shadow: none;
  }
  .c.near {
    background: var(--accent-soft);
    box-shadow: inset 0 0 0 1.5px var(--accent);
  }
  .fine {
    margin: -8px 0 0;
    font-size: 12.5px;
    color: var(--faint);
    line-height: 1.5;
  }
  .alloc {
    display: flex;
    flex-direction: column;
    gap: 12px;
  }
  .alloc .fine {
    margin: 0;
  }
  .acards {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 10px;
  }
  @media (max-width: 1100px) {
    .acards {
      grid-template-columns: 1fr;
    }
  }
  .acard {
    display: flex;
    flex-direction: column;
    gap: 8px;
    padding: 14px;
    text-align: left;
    color: var(--text);
    cursor: pointer;
  }
  .acard.on {
    border-color: var(--accent);
    box-shadow: 0 0 0 1px var(--accent);
  }
  .acard:disabled {
    opacity: 0.55;
    cursor: not-allowed;
  }
  .at {
    display: flex;
    justify-content: space-between;
    align-items: center;
    gap: 6px;
    font-size: 13.5px;
    font-weight: 600;
  }
  .ad {
    font-size: 12.5px;
    color: var(--muted2);
    line-height: 1.45;
    flex: 1;
  }
  .af {
    font-size: 11px;
    color: var(--faint);
  }
  .keys {
    display: grid;
    grid-template-columns: minmax(0, 1.5fr) minmax(0, 1fr);
    gap: 12px;
    align-items: start;
  }
  @media (max-width: 1100px) {
    .keys {
      grid-template-columns: 1fr;
    }
  }
  .keycard {
    padding: 18px;
    display: flex;
    flex-direction: column;
    gap: 12px;
  }
  .keycard.ok {
    border-color: color-mix(in srgb, var(--ok) 40%, var(--line));
  }
  .keycard.bad {
    border-color: color-mix(in srgb, var(--bad) 45%, var(--line));
  }
  .keycard.planned {
    opacity: 0.75;
  }
  .kh {
    display: flex;
    align-items: center;
    gap: 12px;
  }
  .ki {
    width: 34px;
    height: 34px;
    border-radius: 10px;
    display: grid;
    place-items: center;
    background: var(--accent-soft);
    color: var(--accent);
    flex: none;
  }
  .kt {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 2px;
    font-weight: 600;
  }
  .kt small {
    font-weight: 400;
    font-size: 12px;
    color: var(--muted2);
  }
  .keycard p {
    margin: 0;
    font-size: 13px;
    color: var(--muted);
    line-height: 1.5;
  }
  .krow {
    display: flex;
    gap: 8px;
  }
  .krow .btn.icon {
    height: 38px;
    width: 38px;
  }
  .kfoot {
    display: flex;
    justify-content: space-between;
    align-items: center;
    flex-wrap: wrap;
    gap: 10px;
    font-size: 13px;
  }
  .kfoot a {
    display: inline-flex;
    align-items: center;
    gap: 5px;
  }
  .rem {
    display: flex;
    align-items: center;
    gap: 8px;
    color: var(--muted);
    cursor: pointer;
  }
  aside {
    flex: 1 1 340px;
    max-width: 420px;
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
  .reqs {
    list-style: none;
    margin: 0;
    padding: 0;
    border: 1px solid var(--line);
    border-radius: 12px;
  }
  .reqs li {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 12px 14px;
    border-bottom: 1px solid var(--line);
  }
  .reqs li:last-child {
    border-bottom: 0;
  }
  .reqs li.off {
    opacity: 0.55;
  }
  .rn2 {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 3px;
    font-size: 13px;
    font-weight: 500;
  }
  .rn2 small {
    font-weight: 400;
    font-size: 11px;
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
