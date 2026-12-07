<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import MapView, { RAMP } from '../components/MapView.svelte'
  import MapControls from '../components/MapControls.svelte'
  import MapLayers, { type Layer } from '../components/MapLayers.svelte'
  import { app, compactNum, fmtNum } from '../lib/state.svelte'
  import { query, type Row } from '../lib/db'
  import { PROFILES, configFor, runChecks } from '../lib/checks'

  // Map layers (block points are also how "Show on map" shows blocks outside the zones).
  let layer = $state<Layer>('zones')
  let layerBusy = $state(false)
  let blocksGj = $state.raw<GeoJSON.FeatureCollection | null>(null)
  let bgsGj = $state.raw<GeoJSON.FeatureCollection | null>(null)
  let outsideOnly = $state(false)
  let layerToken = ''
  async function setLayer(l: Layer, outside = false) {
    layer = l
    outsideOnly = outside
    if (layerToken !== app.layerToken) {
      blocksGj = null
      bgsGj = null
      layerToken = app.layerToken
    }
    if (l === 'zones' || (l === 'blocks' && blocksGj) || (l === 'bgs' && bgsGj)) return
    layerBusy = true
    try {
      if (l === 'blocks') blocksGj = await app.blocksGeoJson()
      else bgsGj = await app.blockGroupsGeoJson()
    } catch (e) {
      app.toast('bad', `Could not load the layer: ${(e as Error).message}`)
      layer = 'zones'
    } finally {
      layerBusy = false
    }
  }


  // SQL console
  let sqlOpen = $state(false)
  let sql = $state('SELECT * EXCLUDE (geom, _zid)\nFROM result\nORDER BY 2 DESC\nLIMIT 20')
  let sqlRows = $state.raw<Row[] | null>(null)
  let sqlErr = $state('')
  let sqlMs = $state(0)
  let sqlBusy = $state(false)
  async function runSql() {
    sqlBusy = true
    sqlErr = ''
    const t0 = performance.now()
    try {
      const rs = await query(sql)
      sqlRows = rs.map((row) => Object.fromEntries(Object.entries(row).filter(([, v]) => !(v instanceof Uint8Array))))
      sqlMs = Math.round(performance.now() - t0)
    } catch (e) {
      sqlErr = String((e as Error)?.message ?? e)
      sqlRows = null
    } finally {
      sqlBusy = false
    }
  }
  const cell = (v: unknown) => (typeof v === 'number' ? fmtNum(v, 3) : typeof v === 'bigint' ? v.toString() : v == null ? '' : typeof v === 'object' ? JSON.stringify(v) : String(v))

  let mapRef: ReturnType<typeof MapView> | undefined = $state()
  let rows = $state.raw<Row[]>([])
  let column = $state('')
  let mode = $state<'count' | 'density' | 'share'>('count')
  let hover = $state<{ id: number; x: number; y: number } | null>(null)
  let selected = $state<number | null>(null)
  let tableOpen = $state(true)
  let sortCol = $state('')
  let sortDesc = $state(true)
  let loadedSig = ''

  const valueCols = $derived(app.resultCols.filter((c) => c !== app.idField && !app.outKeep.includes(c)))
  const labelOf = $derived(
    new Map([
      ...app.chosen.flatMap((d) => d.columns.map((c) => [c.name, d.label === c.label ? c.label : `${d.label}: ${c.label}`] as const)),
      ...(app.result?.extras ?? []).map((e) => [e.name, e.label] as const),
    ]),
  )

  // Load the result rows once per run.
  $effect(() => {
    const r = app.result
    if (!r || app.running) return
    if (loadedSig === app.resultSig) return
    loadedSig = app.resultSig
    query(`SELECT * EXCLUDE (geom) FROM result ORDER BY _zid`).then((rs) => {
      rows = rs
      // The zone table has just opened under the map: refit once the layout settles.
      requestAnimationFrame(() => setTimeout(() => mapRef?.fit(false), 50))
      if (!valueCols.includes(column)) column = valueCols.find((c) => /^(HH|TOTPOP|POP)$/.test(c)) ?? valueCols[0] ?? ''
      if (!sortCol) sortCol = column
    })
  })

  // Reasonableness checks run on the loaded rows, so changing a limit updates them at once.
  const checks = $derived(app.result && rows.length ? runChecks(rows, { config: app.checkCfg, areaKm2: app.zoneArea }) : null)
  $effect(() => {
    app.checkReport = checks
  })
  let openRule = $state('')
  const zoneName = (id: number) => String(rows.find((x) => Number(x._zid) === id)?.[app.idField] ?? id)
  const SEV = { error: 'alert', warn: 'alert', info: 'info' } as const

  /** Share mode: the column's _SH column when the run wrote one, else its share of its variable's columns. */
  const shareOf = $derived.by(() => {
    if (app.resultCols.includes(`${column}_SH`)) return { cols: null as string[] | null, label: 'share of table total', sh: `${column}_SH` }
    const d = app.chosen.find((x) => x.columns.some((c) => c.name === column))
    if (!d || d.columns.length < 2) return null
    return { cols: d.columns.map((c) => c.name), label: `share of ${d.label.toLowerCase()}`, sh: '' }
  })
  const isRate = $derived(/(_SH|_M|IDX|_RT)$/.test(column) || (app.result?.extras ?? []).some((e) => e.name === column && e.kind !== 'moe'))
  $effect(() => {
    if (mode === 'share' && !shareOf) mode = 'count'
  })
  const values = $derived.by(() => {
    if (!column || !rows.length) return null
    const m = new Map<number, number>()
    for (const r of rows) {
      const id = Number(r._zid)
      const v = Number(r[column] ?? 0)
      if (mode === 'density') m.set(id, v / Math.max((app.zoneArea.get(id) ?? 0) * 247.105, 1e-9))
      else if (mode === 'share' && shareOf) {
        if (shareOf.sh) m.set(id, Number(r[shareOf.sh] ?? 0))
        else {
          const tot = shareOf.cols!.reduce((a, c) => a + Number(r[c] ?? 0), 0)
          m.set(id, tot ? v / tot : 0)
        }
      } else m.set(id, v)
    }
    return m
  })

  // Distribution: 24 bins between min and max, with the hovered or selected zone marked.
  const hist = $derived.by(() => {
    if (!values) return null
    const vs = [...values.values()]
    const lo = Math.min(...vs)
    const hi = Math.max(...vs)
    const n = 24
    const bins = new Array(n).fill(0)
    for (const v of vs) bins[hi > lo ? Math.min(n - 1, Math.floor(((v - lo) / (hi - lo)) * n)) : 0]++
    return { lo, hi, bins, max: Math.max(...bins) }
  })
  const markId = $derived(hover?.id ?? selected)
  const markX = $derived(hist && markId != null && values?.has(markId) ? (hist.hi > hist.lo ? (values.get(markId)! - hist.lo) / (hist.hi - hist.lo) : 0) : null)

  const breaks = $derived.by(() => {
    if (!values) return []
    const vs = [...values.values()].sort((a, b) => a - b)
    const out: number[] = []
    for (let k = 1; k < 6; k++) {
      const v = vs[Math.min(vs.length - 1, Math.floor((k / 6) * vs.length))]
      if (v > (out[out.length - 1] ?? -Infinity) && v > vs[0]) out.push(v)
    }
    return out
  })
  const legendMax = $derived(values ? Math.max(...values.values()) : 0)
  const legendMin = $derived(values ? Math.min(...values.values()) : 0)
  const ramp = $derived(RAMP[app.theme])
  const fmtV = (v: number) =>
    mode === 'share' || (isRate && Math.abs(v) <= 1.5) ? `${(v * 100).toFixed(v < 0.1 ? 1 : 0)}%` : mode === 'density' ? (v < 10 ? v.toFixed(2) : compactNum(v)) : compactNum(v)

  const sorted = $derived.by(() => {
    if (!sortCol) return rows
    const s = [...rows].sort((a, b) => {
      const x = a[sortCol]
      const y = b[sortCol]
      if (typeof x === 'number' && typeof y === 'number') return x - y
      return String(x ?? '').localeCompare(String(y ?? ''), undefined, { numeric: true })
    })
    return sortDesc ? s.reverse() : s
  })
  const tableCols = $derived([app.idField, ...app.outKeep, ...valueCols])
  const hoverRow = $derived(hover ? rows.find((r) => Number(r._zid) === hover!.id) : null)
  const hoverStat = $derived(hover ? app.zoneStats.get(hover.id) : undefined)
  const hoverCols = $derived([column, ...valueCols.filter((c) => c !== column)].slice(0, 6))

  const r = $derived(app.result)
  /** One control-total row per variable (its columns summed), or every column when asked. */
  let allCols = $state(false)
  const controlCols = $derived.by(() => {
    if (!r) return []
    if (allCols) return r.columns.map((c) => ({ key: c.name, label: c.label, title: c.name, zones: c.zones, region: c.region }))
    const used = new Set<string>()
    const rows = app.chosen.flatMap((d) => {
      const names = new Set(d.columns.map((c) => c.name))
      const cs = r.columns.filter((c) => names.has(c.name))
      cs.forEach((c) => used.add(c.name))
      return cs.length ? [{ key: d.id, label: d.label, title: cs.map((c) => c.name).join(' + '), zones: cs.reduce((a, c) => a + c.zones, 0), region: cs.reduce((a, c) => a + c.region, 0) }] : []
    })
    return [...rows, ...r.columns.filter((c) => !used.has(c.name)).map((c) => ({ key: c.name, label: c.label, title: c.name, zones: c.zones, region: c.region }))]
  })
  const pct = (a: number, b: number) => (b ? `${((100 * a) / b).toFixed(1)}%` : '–')

  function sortBy(c: string) {
    if (sortCol === c) sortDesc = !sortDesc
    else {
      sortCol = c
      sortDesc = true
    }
  }
  function pickRow(id: number) {
    selected = id
    mapRef?.flyTo(id)
  }
</script>

<div class="wrap">
  <main>
    <div class="mapbox">
      <MapView
        bind:this={mapRef}
        data={app.zonesGj}
        theme={app.theme}
        {values}
        {breaks}
        {selected}
        fitKey={app.zonesToken}
        basemap={app.basemap}
        highlight={app.highlight?.ids ?? null}
        blocks={layer === 'blocks' ? blocksGj : null}
        blockGroups={layer === 'bgs' ? bgsGj : null}
        {outsideOnly}
        onhover={(id, p) => (hover = id != null && p ? { id, ...p } : null)}
        onselect={(id) => (selected = id)}
      />
      {#if app.highlight || outsideOnly}
        <div class="hlbar card">
          <span class="dot"></span>{outsideOnly ? 'Blocks outside every zone' : app.highlight?.label}
          <button class="btn sm ghost" type="button" onclick={() => { app.highlight = null; if (outsideOnly) setLayer('zones') }}>Clear</button>
        </div>
      {/if}
      <MapControls onzoom={(d) => mapRef?.zoomBy(d)} onfit={() => mapRef?.fit()} />

      {#if r && !app.running}
        <div class="tb">
          <label class="show">
            <span>Show</span>
            <select class="select sm mono" bind:value={column}>
              {#each valueCols as c}<option value={c}>{c} · {labelOf.get(c) ?? c}</option>{/each}
            </select>
          </label>
          <div class="seg" role="group" aria-label="Map values">
            <button type="button" aria-pressed={mode === 'count'} onclick={() => (mode = 'count')}>Count</button>
            <button type="button" aria-pressed={mode === 'density'} onclick={() => (mode = 'density')}>Per acre</button>
            <button type="button" aria-pressed={mode === 'share'} disabled={!shareOf} title={shareOf ? shareOf.label : 'This column has no parts to share'} onclick={() => (mode = 'share')}>Share</button>
          </div>
          <MapLayers inline {layer} onlayer={(l) => setLayer(l)} busy={layerBusy} basemap={app.basemap} onbasemap={(b) => (app.basemap = b)} />
        </div>
        <div class="legend card">
          <span class="lt">{labelOf.get(column) ?? column}{mode === 'density' ? ' per acre' : mode === 'share' ? `, ${shareOf?.label}` : ''} · quantiles</span>
          <div class="ramp">
            {#each [legendMin, ...breaks] as b, i}
              <span class="cls"><span class="sw" style:background={ramp[Math.min(i, ramp.length - 1)]}></span><span class="mono">{fmtV(b)}</span></span>
            {/each}
            <span class="cls end"><span class="mono">{fmtV(legendMax)}</span></span>
          </div>
        </div>
      {/if}

      {#if hover && hoverRow}
        <div class="card hovercard" style:left="{Math.min(hover.x + 16, 9999)}px" style:top="{hover.y + 16}px">
          <div class="hc-h"><span>Zone {hoverRow[app.idField]}</span><span class="mono">{hoverStat ? `${hoverStat.blocks} blocks · ${hoverStat.bgs} BG${hoverStat.bgs === 1 ? '' : 's'}` : 'no blocks'} · {fmtNum(app.zoneArea.get(hover.id), 2)} km²</span></div>
          <dl>
            {#each hoverCols as c}
              <dt class:cur={c === column} title={labelOf.get(c) ?? c}><span class="mono">{c}</span> {labelOf.get(c)?.split(': ').pop() ?? ''}</dt>
              <dd class="num">{fmtNum(Number(hoverRow[c]), 1)}</dd>
            {/each}
          </dl>
        </div>
      {/if}

      {#if app.running || (!r && !app.runError)}
        <div class="runpanel card">
          <div class="rh"><span class="spin"></span>Computing {app.columnCount} columns</div>
          <ol>
            {#each app.progress as p, i}
              <li class:done={i < app.progress.length - 1}><span class="pd"></span>{p}</li>
            {/each}
          </ol>
          <p>Fetching live data. Later runs reuse cached responses.</p>
        </div>
      {:else if app.runError}
        <div class="runpanel card err">
          <div class="rh"><Icon name="alert" size={16} />The run stopped</div>
          <p>{app.runError}</p>
          <div class="ra">
            <button class="btn sm" type="button" onclick={() => app.run()}><Icon name="refresh" size={14} />Try again</button>
            <button class="btn sm ghost" type="button" onclick={() => app.go('sources')}>Year & sources</button>
          </div>
        </div>
      {/if}
    </div>

    {#if r && !app.running}
      <section class="zt" class:open={tableOpen}>
        <div class="zth">
          <button class="btn ghost sm" type="button" onclick={() => (tableOpen = !tableOpen)}><Icon name="table" size={15} />Zone table<Icon name={tableOpen ? 'chevd' : 'chev'} size={14} /></button>
          <span class="mono dimc">{fmtNum(rows.length)} rows × {tableCols.length} columns</span>
          {#if app.stale}<span class="badge warn">Out of date: settings changed</span>{/if}
          <button class="btn sm sqlbtn" type="button" aria-pressed={sqlOpen} onclick={() => { sqlOpen = !sqlOpen; tableOpen = true }}><Icon name="cmd" size={13} />SQL</button>
        </div>
        {#if tableOpen && sqlOpen}
          <div class="sqlc">
            <div class="sqled">
              <textarea class="input mono" spellcheck="false" bind:value={sql} rows="4" aria-label="SQL query" onkeydown={(e) => (e.ctrlKey || e.metaKey) && e.key === 'Enter' && runSql()}></textarea>
              <div class="sqla">
                <button class="btn sm primary" type="button" onclick={runSql} disabled={sqlBusy}><Icon name="play" size={12} />Run</button>
                <span class="fine">Ctrl+Enter · DuckDB in this tab. Tables: <span class="mono">result, zones, blocks, block_out, acs_wide, dec_wide, zb</span></span>
              </div>
            </div>
            {#if sqlErr}<div class="alert bad"><Icon name="alert" />{sqlErr}</div>{/if}
            {#if sqlRows}
              <div class="tw scroll sqlr">
                {#if sqlRows.length}
                  {@const cols = Object.keys(sqlRows[0])}
                  <table>
                    <thead><tr>{#each cols as c}<th>{c}</th>{/each}</tr></thead>
                    <tbody>
                      {#each sqlRows.slice(0, 500) as row}
                        <tr>{#each cols as c}<td class:num={typeof row[c] === 'number'}>{cell(row[c])}</td>{/each}</tr>
                      {/each}
                    </tbody>
                  </table>
                {/if}
                <p class="more">{fmtNum(sqlRows.length)} rows{sqlRows.length > 500 ? ' (showing 500)' : ''} · {sqlMs} ms</p>
              </div>
            {/if}
          </div>
        {:else if tableOpen}
          <div class="tw scroll">
            <table>
              <thead>
                <tr>
                  {#each tableCols as c}
                    <th class:num={valueCols.includes(c)} class:cur={c === column}>
                      <button type="button" onclick={() => sortBy(c)} title={labelOf.get(c) ?? c}>{c}{#if sortCol === c}<Icon name={sortDesc ? 'chevd' : 'chev'} size={12} />{/if}</button>
                    </th>
                  {/each}
                </tr>
              </thead>
              <tbody>
                {#each sorted.slice(0, 500) as row (row._zid)}
                  <tr class:sel={Number(row._zid) === selected} onclick={() => pickRow(Number(row._zid))}>
                    {#each tableCols as c}
                      <td class:num={valueCols.includes(c)}>{valueCols.includes(c) ? fmtNum(Number(row[c]), 1) : (row[c] ?? '')}</td>
                    {/each}
                  </tr>
                {/each}
              </tbody>
            </table>
            {#if rows.length > 500}<p class="more">Showing 500 of {fmtNum(rows.length)} zones, sorted by {sortCol}. The export has all of them.</p>{/if}
          </div>
        {/if}
      </section>
    {/if}
  </main>

  <aside>
    <div class="body scroll">
      <div class="sec">
        <h2>Quality checks</h2>
        {#if r}
          <p class="lead mono">{fmtNum(r.blocks)} blocks → {fmtNum(app.zones?.count)} zones · {(r.ms / 1000).toFixed(1)} s</p>
        {:else}
          <p class="lead">Results appear when the run finishes.</p>
        {/if}
      </div>
      {#if app.stale && r && !app.running}
        <div class="alert warn"><Icon name="refresh" size={15} /><span>Settings changed since this run. <button class="linkbtn" type="button" onclick={() => app.run()}>Run again</button></span></div>
      {/if}
      {#if r}
        <section>
          <h3 class="eyebrow">Control totals</h3>
          <div class="ct">
            <div class="cth"><span>Variable</span><span>Zones</span><span>Source</span><span>Diff</span></div>
            {#each controlCols as c (c.key)}
              {@const d = c.region ? (c.zones - c.region) / c.region : 0}
              <div class="ctr" title={c.title}>
                <span class="cl">{c.label}</span>
                <span class="num">{fmtNum(c.zones)}</span>
                <span class="num dim">{fmtNum(c.region)}</span>
                <span class="num diff" class:okd={Math.abs(d) < 0.0005} class:warnd={Math.abs(d) >= 0.0005}>{d >= 0 ? '' : '−'}{Math.abs(d * 100).toFixed(2)}%</span>
              </div>
            {/each}
          </div>
          <button class="linkbtn" type="button" onclick={() => (allCols = !allCols)}>{allCols ? 'One row per variable' : `Show all ${r.columns.length} columns`}</button>
          <p class="fine">Source = sum of blocks and schools in the {r.counties.length === 1 ? r.counties[0].name : `${r.counties.length} intersected counties`}. Diff is what falls outside your zones.</p>
        </section>
        {#if r.parts.length}
          <section>
            <h3 class="eyebrow">Parts add up</h3>
            {#each r.parts as p}
              <div class="ck"><span class={p.zonesOk === p.zones ? 'ok' : 'warn'}><Icon name={p.zonesOk === p.zones ? 'check' : 'alert'} size={15} /></span><span class="f">{p.label}</span><span class="mono v">{p.zonesOk} / {p.zones}</span></div>
            {/each}
          </section>
        {/if}
        {#if checks}
          <section>
            <h3 class="eyebrow">Reasonableness · {checks.findings.filter((f) => f.rule.severity !== 'info').length} to look at</h3>
            <label class="fine" for="chk-profile">Limits from</label>
            <select id="chk-profile" class="select sm" value={app.checkCfg.profile} onchange={(e) => (app.checkCfg = e.currentTarget.value === 'custom' ? { ...app.checkCfg, profile: 'custom' } : configFor(e.currentTarget.value))}>
              {#each PROFILES as p}<option value={p.id}>{p.name}</option>{/each}
              {#if app.checkCfg.profile === 'custom'}<option value="custom">Custom</option>{/if}
            </select>
            <p class="fine">{PROFILES.find((p) => p.id === app.checkCfg.profile)?.source ?? 'Your own limits.'}</p>
            <div class="lim">
              <label>Persons per household above
                <input class="input sm mono" type="number" min="1" step="0.5" placeholder="none" value={app.checkCfg.maxPph ?? ''} oninput={(e) => (app.checkCfg = { ...app.checkCfg, profile: 'custom', maxPph: e.currentTarget.value === '' ? null : +e.currentTarget.value })} />
              </label>
              <label>Outlier score above
                <input class="input sm mono" type="number" min="2" step="0.5" value={app.checkCfg.outlierK} oninput={(e) => (app.checkCfg = { ...app.checkCfg, profile: 'custom', outlierK: Math.max(1, +e.currentTarget.value || 3.5) })} />
              </label>
            </div>
            {#each checks.findings as f (f.rule.id)}
              <div class="ck">
                <span class={f.rule.severity === 'info' ? 'dim' : 'warn'}><Icon name={SEV[f.rule.severity]} size={15} /></span>
                <span class="f">
                  <button class="linkbtn" type="button" aria-expanded={openRule === f.rule.id} onclick={() => (openRule = openRule === f.rule.id ? '' : f.rule.id)}>{f.rule.label}</button>
                  <span class="mono v">{f.ids.length}</span>
                  <button class="linkbtn" type="button" onclick={() => { app.highlight = { ids: f.ids, label: `${f.ids.length} zones: ${f.rule.label.toLowerCase()}` }; mapRef?.fitIds(f.ids) }}>Show on map</button>
                  {#if openRule === f.rule.id}
                    <span class="fine">{f.rule.help}</span>
                    {#each f.examples as ex}<span class="fine mono">Zone {zoneName(ex.id)}: {ex.text}</span>{/each}
                  {/if}
                </span>
              </div>
            {:else}
              <div class="ck"><span class="ok"><Icon name="check" size={15} /></span><span class="f">No zone stands out ({fmtNum(checks.zones)} checked)</span></div>
            {/each}
            {#if checks.skipped.length}
              <p class="fine" title={checks.skipped.map((s) => `${s.rule}: ${s.why}`).join('; ')}>
                {checks.skipped.length} {checks.skipped.length === 1 ? 'check' : 'checks'} not run{checks.missing.length ? `: this run has no ${checks.missing.join(', ')}. Add the Population & housing variables to run them.` : '.'}
              </p>
            {/if}
            {#if checks.region.length}
              <dl class="src">
                {#each checks.region as g}
                  <dt>{g.label}</dt><dd class="mono" class:warn={g.ok === false}>{g.value}{g.ok === false ? ` · ${g.note}` : ''}</dd>
                {/each}
              </dl>
              <p class="fine">Study-area rates: compare them with your last model's and with the ACS for your region.</p>
            {/if}
          </section>
        {/if}
        <section>
          <h3 class="eyebrow">Warnings · {app.warnings.length}</h3>
          {#each app.warnings as w}
            <div class="wcard">
              <span class="warn"><Icon name="alert" size={15} /></span>
              <span class="f">{w}
                {#if /outside every zone/.test(w)}
                  <button class="linkbtn" type="button" onclick={() => setLayer('blocks', true)}>Show on map</button>
                {:else if /no block internal point/.test(w)}
                  {@const ids = (app.zonesGj?.features ?? []).map((f) => Number(f.id)).filter((id) => !app.zoneStats.has(id))}
                  <button class="linkbtn" type="button" onclick={() => { app.highlight = { ids, label: `${ids.length} zones without blocks` }; mapRef?.fitIds(ids) }}>Show on map</button>
                {:else if /overlap/.test(w)}
                  {@const ids = [...new Set(app.overlaps.flatMap((o) => [o.a, o.b]))]}
                  <button class="linkbtn" type="button" onclick={() => { app.highlight = { ids, label: `${ids.length} overlapping zones` }; mapRef?.fitIds(ids) }}>Show on map</button>
                {/if}
              </span>
            </div>
          {:else}
            <div class="ck"><span class="ok"><Icon name="check" size={15} /></span><span class="f">No warnings</span></div>
          {/each}
        </section>
        {#if hist}
          <section>
            <h3 class="eyebrow">Distribution · {column}{mode === 'density' ? ' per acre' : mode === 'share' ? ' share' : ''}</h3>
            <div class="hist" role="img" aria-label="Histogram of {column} across zones">
              {#each hist.bins as b, i}
                <span class="hb" style:height="{hist.max ? Math.max(b ? 4 : 0, (b / hist.max) * 100) : 0}%" style:background={ramp[Math.min(ramp.length - 1, Math.floor((i / hist.bins.length) * ramp.length))]} title="{b} zones"></span>
              {/each}
              {#if markX != null}<span class="mark" style:left="{markX * 100}%"></span>{/if}
            </div>
            <div class="hx mono"><span>{fmtV(hist.lo)}</span>{#if markId != null && values?.has(markId)}<span class="cur">Zone {rows.find((x) => Number(x._zid) === markId)?.[app.idField]} · {fmtV(values.get(markId)!)}</span>{/if}<span>{fmtV(hist.hi)}</span></div>
          </section>
        {/if}
        <section>
          <h3 class="eyebrow">Sources used</h3>
          <dl class="src">
            {#if r.vintages.acs}<dt>ACS 5-year</dt><dd class="mono">{r.vintages.acs - 4}–{r.vintages.acs}</dd>{/if}
            {#if r.vintages.dec}<dt>Decennial</dt><dd class="mono">{r.census} {r.census >= 2020 ? 'DHC' : 'SF1'}</dd>{/if}
            <dt>Blocks</dt><dd class="mono">{r.census} TIGERweb</dd>
            {#if r.vintages.nces}<dt>NCES schools</dt><dd class="mono">{r.vintages.nces} · {fmtNum(r.schools)}</dd>{/if}
            {#if r.vintages.private}<dt>Private schools</dt><dd class="mono">{r.vintages.private} · {fmtNum(r.points.find((p) => p.layer.includes('private'))?.n)}</dd>{/if}
            {#if r.vintages.college}<dt>Colleges</dt><dd class="mono">{r.vintages.college} · {fmtNum(r.points.find((p) => p.layer.includes('postsecondary'))?.n)}</dd>{/if}
            {#if r.vintages.pep}<dt>Pop. Estimates</dt><dd class="mono">{r.vintages.pep}</dd>{/if}
            <dt>Allocation</dt><dd class="mono">{r.allocation === 'area' ? 'Area-weighted' : 'Block-weighted'}{r.integerized ? ' · whole numbers' : ''}</dd>
          </dl>
        </section>
      {/if}
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={() => app.go('variables')}>Back</button>
      {#if app.stale && r && !app.running}
        <button class="btn" type="button" onclick={() => app.run()}><Icon name="refresh" size={15} />Run again</button>
      {:else}
        <button class="btn primary" type="button" disabled={!r || app.running || app.stale} onclick={() => app.go('export')}>Export<Icon name="arrow" size={15} /></button>
      {/if}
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
    display: flex;
    flex-direction: column;
    min-height: 0;
  }
  .mapbox {
    flex: 1;
    position: relative;
    min-height: 380px;
    overflow: hidden;
  }
  .tb {
    position: absolute;
    top: 16px;
    left: 16px;
    z-index: 2;
    display: flex;
    flex-wrap: wrap;
    gap: 8px;
    align-items: center;
  }
  .show {
    display: flex;
    align-items: center;
    gap: 8px;
    padding: 3px 3px 3px 12px;
    border: 1px solid var(--line2);
    border-radius: 10px;
    background: var(--overlay);
    font-size: 12.5px;
    color: var(--muted);
  }
  .show .select {
    max-width: 320px;
    border-color: transparent;
    background-color: var(--chip);
  }
  .tb .seg {
    background: var(--overlay);
  }
  .mapbox :global(.maplibregl-ctrl-bottom-left) {
    margin-bottom: 92px;
  }
  .hlbar {
    position: absolute;
    top: auto;
    bottom: 16px;
    right: 56px;
    z-index: 4;
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 4px 4px 4px 12px;
    font-size: 12.5px;
    background: var(--overlay);
    backdrop-filter: blur(6px);
  }
  .hlbar .dot {
    width: 10px;
    height: 10px;
    border: 2px solid #ff5f56;
    border-radius: 3px;
  }
  .sqlbtn {
    margin-left: auto;
  }
  .sqlbtn[aria-pressed='true'] {
    border-color: var(--accent);
    color: var(--accent);
  }
  .sqlc {
    display: flex;
    flex-direction: column;
    gap: 8px;
    padding: 0 16px 10px;
    min-height: 0;
    flex: 1;
    overflow: auto;
  }
  .sqled textarea {
    width: 100%;
    height: auto;
    min-height: 84px;
    padding: 8px 10px;
    font-size: 12.5px;
    line-height: 1.5;
    resize: vertical;
  }
  .sqla {
    display: flex;
    align-items: center;
    gap: 10px;
    margin-top: 6px;
  }
  .sqla .fine {
    margin: 0;
  }
  .sqlr {
    flex: none;
    max-height: none;
  }
  .hist {
    position: relative;
    height: 64px;
    display: flex;
    align-items: flex-end;
    gap: 2px;
    border-bottom: 1px solid var(--line2);
  }
  .hb {
    flex: 1;
    border-radius: 2px 2px 0 0;
    min-width: 0;
  }
  .mark {
    position: absolute;
    top: -4px;
    bottom: -4px;
    width: 2px;
    margin-left: -1px;
    background: var(--accent);
  }
  .hx {
    display: flex;
    justify-content: space-between;
    gap: 8px;
    font-size: 10.5px;
    color: var(--faint);
  }
  .hx .cur {
    color: var(--accent);
  }
  .legend {
    position: absolute;
    left: 16px;
    bottom: 16px;
    z-index: 2;
    padding: 10px 12px;
    display: flex;
    flex-direction: column;
    gap: 8px;
    background: var(--overlay);
    max-width: calc(100% - 32px);
  }
  .lt {
    font-size: 12px;
    color: var(--muted);
  }
  .ramp {
    display: flex;
    align-items: flex-start;
  }
  .cls {
    display: flex;
    flex-direction: column;
    gap: 4px;
    width: 44px;
    font-size: 10.5px;
    color: var(--muted2);
  }
  .cls.end {
    width: auto;
    padding-top: 12px;
  }
  .sw {
    height: 8px;
  }
  .hovercard {
    position: absolute;
    z-index: 4;
    width: 260px;
    padding: 12px 14px;
    background: var(--overlay);
    border-color: var(--line3);
    box-shadow: var(--shadow);
    pointer-events: none;
    backdrop-filter: blur(6px);
  }
  .hc-h {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    margin-bottom: 8px;
    font-size: 13px;
    font-weight: 600;
  }
  .hc-h .mono {
    font-size: 11px;
    color: var(--faint);
    font-weight: 400;
  }
  dl {
    margin: 0;
    display: grid;
    grid-template-columns: 1fr auto;
    gap: 4px 12px;
    font-size: 12px;
  }
  dt {
    color: var(--muted2);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  dt.cur {
    color: var(--text);
  }
  dd {
    margin: 0;
    text-align: right;
  }
  .runpanel {
    position: absolute;
    z-index: 5;
    top: 50%;
    left: 50%;
    transform: translate(-50%, -50%);
    width: min(440px, calc(100% - 32px));
    padding: 18px 20px;
    display: flex;
    flex-direction: column;
    gap: 12px;
    background: var(--overlay);
    box-shadow: var(--shadow);
    backdrop-filter: blur(8px);
  }
  .runpanel.err {
    border-color: color-mix(in srgb, var(--bad) 45%, var(--line));
  }
  .rh {
    display: flex;
    align-items: center;
    gap: 10px;
    font-weight: 600;
  }
  .runpanel.err .rh {
    color: var(--bad);
  }
  .runpanel ol {
    list-style: none;
    margin: 0;
    padding: 0;
    display: flex;
    flex-direction: column;
    gap: 6px;
    font-size: 12.5px;
    font-family: var(--mono);
    color: var(--text2);
    max-height: 240px;
    overflow: auto;
  }
  .runpanel li {
    display: flex;
    gap: 8px;
    align-items: center;
  }
  .runpanel li.done {
    color: var(--faint);
  }
  .pd {
    width: 6px;
    height: 6px;
    border-radius: 50%;
    background: var(--accent);
    flex: none;
  }
  .runpanel li.done .pd {
    background: var(--ok);
  }
  .runpanel p {
    margin: 0;
    font-size: 12.5px;
    color: var(--muted2);
    line-height: 1.5;
  }
  .ra {
    display: flex;
    gap: 8px;
  }
  .spin {
    width: 16px;
    height: 16px;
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
  .zt {
    border-top: 1px solid var(--line);
    background: var(--panel);
    display: flex;
    flex-direction: column;
  }
  .zt.open {
    flex: 0 0 auto;
    height: clamp(220px, 36vh, 420px);
  }
  .zth {
    display: flex;
    align-items: center;
    gap: 12px;
    padding: 6px 12px;
    border-bottom: 1px solid var(--line);
  }
  .dimc {
    font-size: 11.5px;
    color: var(--faint);
  }
  .tw {
    flex: 1;
    min-height: 0;
  }
  table {
    border-collapse: separate;
    border-spacing: 0;
    font-size: 12.5px;
    min-width: 100%;
  }
  th {
    position: sticky;
    top: 0;
    background: var(--panel);
    border-bottom: 1px solid var(--line2);
    text-align: left;
    z-index: 1;
  }
  th button {
    display: inline-flex;
    align-items: center;
    gap: 4px;
    border: 0;
    background: none;
    padding: 8px 12px;
    font-family: var(--mono);
    font-size: 11.5px;
    color: var(--muted2);
    white-space: nowrap;
  }
  th.num button {
    justify-content: flex-end;
    width: 100%;
  }
  th.cur button {
    color: var(--link);
  }
  td {
    padding: 6px 12px;
    border-bottom: 1px solid var(--line);
    white-space: nowrap;
  }
  td.num {
    text-align: right;
  }
  tr {
    cursor: pointer;
  }
  tbody tr:hover td {
    background: var(--active);
  }
  tr.sel td {
    background: var(--accent-soft);
  }
  .more {
    margin: 0;
    padding: 10px 12px;
    font-size: 12px;
    color: var(--faint);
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
    gap: 20px;
    padding: 20px 22px;
    min-height: 0;
  }
  .sec {
    display: flex;
    flex-direction: column;
    gap: 4px;
  }
  h2 {
    margin: 0;
    font-size: 15px;
    font-weight: 600;
  }
  .lead {
    margin: 0;
    font-size: 12.5px;
    color: var(--muted2);
  }
  section {
    display: flex;
    flex-direction: column;
    gap: 10px;
  }
  .cth,
  .ctr {
    display: grid;
    grid-template-columns: minmax(0, 1fr) auto auto 58px;
    gap: 10px;
    padding: 8px 0;
    font-size: 13px;
  }
  .cth {
    color: var(--muted2);
    font-size: 12px;
    border-bottom: 1px solid var(--line);
  }
  .cth span:not(:first-child),
  .ctr span:not(:first-child) {
    text-align: right;
  }
  .ctr .num {
    font-family: var(--mono);
    font-size: 12.5px;
  }
  .cl {
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .diff.okd {
    color: var(--ok);
  }
  .diff.warnd {
    color: var(--warn);
  }
  .wcard {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    padding: 14px;
    border-radius: 12px;
    background: color-mix(in srgb, var(--warn) 8%, var(--panel));
    font-size: 13px;
    line-height: 1.5;
  }
  .wcard .f {
    display: flex;
    flex-direction: column;
    align-items: flex-start;
    gap: 6px;
  }
  .wcard :global(svg) {
    margin-top: 2px;
  }
  .dim {
    color: var(--muted2);
  }
  .fine {
    margin: 0;
    font-size: 12px;
    color: var(--faint);
    line-height: 1.5;
  }
  .ck {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    font-size: 13px;
    line-height: 1.45;
  }
  .f {
    flex: 1;
  }
  .v {
    color: var(--muted);
  }
  .ok {
    color: var(--ok);
  }
  .warn {
    color: var(--warn);
  }
  .src {
    grid-template-columns: auto 1fr;
    font-size: 12.5px;
  }
  .src dd {
    color: var(--muted);
  }
  .lim {
    display: grid;
    gap: 6px;
    margin: 6px 0 8px;
    font-size: 12.5px;
  }
  .lim label {
    display: flex;
    justify-content: space-between;
    align-items: center;
    gap: 8px;
  }
  .lim input {
    width: 80px;
  }
  .dim {
    color: var(--muted);
  }
  .linkbtn {
    border: 0;
    padding: 0;
    background: none;
    color: var(--link);
    text-decoration: underline;
    text-underline-offset: 3px;
  }
  .footer {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 22px;
    border-top: 1px solid var(--line);
  }
</style>
