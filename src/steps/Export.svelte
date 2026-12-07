<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import Select from '../components/Select.svelte'
  import { app, fmtNum } from '../lib/state.svelte'
  import { download, exportBundle, FORMATS, previewShortNames, type ExportFormat } from '../lib/export'
  import { sourceCrs } from '../lib/zones'

  let formats = $state<ExportFormat[]>(['gpkg'])
  let crs = $state<'source' | 'wgs84'>('source')
  let baseName = $state(`${(app.zones?.fileName ?? 'zones').replace(/\.[^.]+$/, '').replace(/[^\w.-]+/g, '_')}_se_${app.year}`)
  let decimals = $state(2)
  let docs = $state(true)
  let busy = $state(false)
  let last = $state<{ name: string; size: number; ms: number; notes: string[]; files: { name: string; bytes: number }[] } | null>(null)
  let copied = $state(false)
  let err = $state('')

  const src = sourceCrs()
  const srcLabel = $derived(src?.code ? `${src.label} · ${src.code}` : (src?.label ?? 'source'))
  const anyCrs = $derived(formats.some((f) => FORMATS.find((x) => x.id === f)!.crs === 'any'))
  const valueCols = $derived(app.resultCols)
  const shortMap = $derived(previewShortNames(valueCols).filter((x) => x.full !== x.short))
  const zipped = $derived(formats.length > 1 || formats.includes('shp') || docs || !!app.parentField)
  const rollName = $derived(app.parentField ? `${baseName}_by_${app.parentField.replace(/[^\w.-]+/g, '_')}.csv` : '')
  const sizeOf = (name: string) => last?.files.find((f) => f.name === name)?.bytes
  const fmtBytes = (b: number) => (b >= 1048576 ? `${(b / 1048576).toFixed(1)} MB` : b >= 1024 ? `${Math.round(b / 1024)} KB` : `${b} B`)
  // Rough sizes before writing (exact ones replace them after a download): vertices and cells times typical bytes.
  const vertices = $derived.by(() => {
    let n = 0
    const walk = (c: unknown): void => {
      if (Array.isArray(c) && typeof c[0] === 'number') n++
      else if (Array.isArray(c)) c.forEach(walk)
    }
    for (const f of app.zonesGj?.features ?? []) if (f.geometry && 'coordinates' in f.geometry) walk(f.geometry.coordinates)
    return n
  })
  const cells = $derived((app.zones?.count ?? 0) * (valueCols.length + 1 + app.outKeep.length))
  const estimate = (f: ExportFormat | 'docs'): number => {
    const geom = vertices * 16
    switch (f) {
      case 'gpkg': return geom * 1.15 + cells * 9 + 98304
      case 'shp': return geom * 1.05 + cells * 14
      case 'parquet': return (geom + cells * 8) * 0.55
      case 'fgb': return geom * 1.05 + cells * 9
      case 'geojson': return vertices * 40 + cells * 16
      case 'kml': return vertices * 44 + cells * 40
      case 'csv': return cells * 9
      case 'xlsx': return cells * 7 + 8192
      default: return 4096
    }
  }
  const approx = (b: number) => `≈ ${fmtBytes(Math.max(1024, b))}`
  const totalEst = $derived(
    formats.reduce((a, f) => a + estimate(f), 0) * (zipped ? 0.6 : 1) + (docs ? 12000 : 0),
  )
  const snippet = $derived.by(() => {
    const lines = ['INSTALL spatial; LOAD spatial;', '']
    for (const f of FORMATS.map((x) => x.id).filter((x) => formats.includes(x))) {
      const x = FORMATS.find((y) => y.id === f)!
      if (f === 'parquet') lines.push(`SELECT * FROM '${baseName}.parquet';`)
      else if (f === 'csv') lines.push(`SELECT * FROM read_csv('${baseName}.csv');`)
      else if (f === 'xlsx') lines.push(`INSTALL excel; LOAD excel;`, `SELECT * FROM read_xlsx('${baseName}.xlsx', sheet = 'zones');`)
      else lines.push(`SELECT * FROM ST_Read('${baseName}.${f === 'shp' ? 'shp' : x.ext}');`)
    }
    return lines.join('\n')
  })
  async function copySnippet() {
    try {
      await navigator.clipboard.writeText(snippet)
      copied = true
      setTimeout(() => (copied = false), 1500)
    } catch {
      app.toast('warn', 'The browser did not allow copying; select the text instead.')
    }
  }
  const outName = $derived(
    zipped
      ? formats.length === 1
        ? `${baseName}_${formats[0] === 'shp' ? 'shp' : FORMATS.find((x) => x.id === formats[0])!.ext}.zip`
        : `${baseName}.zip`
      : `${baseName}.${FORMATS.find((x) => x.id === formats[0])?.ext ?? ''}`,
  )
  const contents = $derived([
    ...formats.map((f) => {
      const x = FORMATS.find((y) => y.id === f)!
      return { icon: 'file' as const, name: f === 'shp' ? `${baseName}_shp.zip` : `${baseName}.${x.ext}`, note: '', file: f === 'shp' ? `${baseName}.shp` : `${baseName}.${x.ext}`, est: estimate(f) }
    }),
    ...(app.parentField ? [{ icon: 'table' as const, name: rollName, note: `Totals by ${app.parentField}`, file: rollName, est: cells * 2 }] : []),
    ...(docs
      ? [
          { icon: 'book' as const, name: 'data_dictionary.csv', note: 'Field, label, source table, vintage, weight', file: 'data_dictionary.csv', est: valueCols.length * 160 },
          { icon: 'book' as const, name: 'methods.md', note: 'Sources, allocation and QA results, ready to cite', file: 'methods.md', est: 6000 },
          { icon: 'refresh' as const, name: 'recipe.json', note: 'Rerun next year with one click', file: 'recipe.json', est: 2500 },
        ]
      : []),
  ])

  function toggle(f: ExportFormat) {
    formats = formats.includes(f) ? formats.filter((x) => x !== f) : [...formats, f]
  }
  /** "Table only" stands for CSV and Excel together; its chips pick either one. */
  const tableOn = $derived(formats.includes('csv') || formats.includes('xlsx'))
  function toggleTable() {
    formats = tableOn ? formats.filter((x) => x !== 'csv' && x !== 'xlsx') : [...formats, 'csv', 'xlsx']
  }
  const info = (id: ExportFormat) => FORMATS.find((f) => f.id === id)!
  const BLURB: Partial<Record<ExportFormat, string>> = {
    gpkg: 'One file, full names, opens everywhere',
    shp: 'For TransCAD, Cube and older tools',
    parquet: 'Smallest; for Python, R and DuckDB',
    fgb: 'Streams fast in web maps',
    geojson: 'Always in WGS 84',
    kml: 'For Google Earth',
  }


  async function go() {
    const ctx = app.exportContext()
    if (!ctx) return
    busy = true
    err = ''
    try {
      const order = FORMATS.map((f) => f.id).filter((f) => formats.includes(f))
      const recipeExtra = JSON.parse(app.recipe())
      for (const k of ['app', 'version', 'created', 'year', 'zones', 'vintages', 'counties', 'variables']) delete recipeExtra[k]
      const out = await exportBundle(ctx, { formats: order, crs, baseName, decimals, docs, recipeExtra })
      download(out.blob, out.fileName)
      last = { name: out.fileName, size: out.blob.size, ms: out.ms, notes: out.notes, files: out.files }
      app.toast('ok', `${out.fileName} saved (${(out.blob.size / 1024 / 1024).toFixed(2)} MB).`)
    } catch (e) {
      err = String((e as Error)?.message ?? e)
    } finally {
      busy = false
    }
  }
</script>

{#snippet card(id: ExportFormat)}
  {@const f = info(id)}
  {@const on = formats.includes(id)}
  <button type="button" class="fmt" class:on aria-pressed={on} title={f.blurb} onclick={() => toggle(id)}>
    <span class="fh"><span class="fn">{f.label}</span>{#if on}<span class="tick"><Icon name="check" size={12} /></span>{/if}</span>
    <span class="mono fe">.{id === 'shp' ? 'zip' : f.ext}</span>
    <span class="fb">{BLURB[id] ?? f.blurb}</span>
  </button>
{/snippet}

<div class="wrap">
  <main class="scroll">
    <div class="inner">
      <div class="sec">
        <h1>Export</h1>
        <p class="lead">Written in your browser. Pick one format or several; they land in the same bundle.</p>
      </div>

      <section>
        <h2 class="eyebrow">Format</h2>
        <div class="fmts">
          {#each ['gpkg', 'shp', 'parquet'] as const as id}
            {@render card(id)}
          {/each}
          <button type="button" class="fmt" disabled title="No browser library writes file geodatabases yet; GeoPackage opens directly in ArcGIS Pro">
            <span class="fh"><span class="fn">File geodatabase</span><span class="badge">Planned</span></span>
            <span class="mono fe">.gdb.zip</span>
            <span class="fb">For ArcGIS Pro</span>
          </button>
          {#each ['fgb', 'geojson', 'kml'] as const as id}
            {@render card(id)}
          {/each}
          <div class="fmt" class:on={tableOn} role="button" tabindex="0" aria-pressed={tableOn} onclick={toggleTable} onkeydown={(e) => (e.key === 'Enter' || e.key === ' ') && (e.preventDefault(), toggleTable())}>
            <span class="fh"><span class="fn">Table only</span>{#if tableOn}<span class="tick"><Icon name="check" size={12} /></span>{/if}</span>
            <span class="mono fe sub">
              {#each ['csv', 'xlsx'] as const as t}
                <button type="button" class="subf" aria-pressed={formats.includes(t)} title={info(t).blurb} onclick={(e) => { e.stopPropagation(); toggle(t) }}>.{t}</button>
              {/each}
            </span>
            <span class="fb">No geometry, keyed on {app.idField}</span>
          </div>
        </div>
      </section>

      <section>
        <h2 class="eyebrow">Rerun outside the browser</h2>
        <div class="fmts">
          <button type="button" class="fmt" disabled title="Planned: the run as an R script, from the zone file to the output, with the app's own SQL">
            <span class="fh"><span class="fn">R script</span><span class="badge">Planned</span></span>
            <span class="mono fe">.R</span>
            <span class="fb">sf and duckdb, with the run's own SQL</span>
          </button>
          <button type="button" class="fmt" disabled title="Planned: the run as a Python script, from the zone file to the output, with the app's own SQL">
            <span class="fh"><span class="fn">Python script</span><span class="badge">Planned</span></span>
            <span class="mono fe">.py</span>
            <span class="fb">geopandas and duckdb, PEP 723 header</span>
          </button>
        </div>
        <p class="rerun">recipe.json, in the bundle with the data dictionary and methods, reruns the same settings in this app.</p>
      </section>

      <section class="opts">
        <div class="grid">
          <label class="fld">
            Coordinate system
            <Select ariaLabel="Coordinate system" disabled={!anyCrs} value={crs} onchange={(v) => (crs = v as typeof crs)} options={[{ value: 'source', label: `Same as upload · ${srcLabel}` }, { value: 'wgs84', label: 'WGS 84 · EPSG:4326' }]} />
          </label>
          <label class="fld">
            File name
            <input class="input mono" bind:value={baseName} />
          </label>
        </div>
        <div class="optline">
          <label>Decimal places
            <Select size="sm" width="72px" ariaLabel="Decimal places" title="ACS values are split to blocks, so they are fractional. Counts that are always whole stay integers." value={decimals} onchange={(v) => (decimals = Number(v))} options={[0, 1, 2, 3, 4].map((d) => ({ value: d, label: String(d) }))} />
          </label>
          <label><input class="check" type="checkbox" bind:checked={docs} />Include data dictionary, methods and recipe</label>
          {#if formats.some((f) => f === 'geojson' || f === 'kml')}<span class="fine">GeoJSON and KML are always WGS 84.</span>{/if}
        </div>
      </section>

      <section>
        <div class="bhead"><h2>{zipped ? 'Bundle' : 'File'}</h2><span class="mono">{last ? `${fmtBytes(last.size)}${zipped ? ' zipped' : ''}` : `${approx(totalEst)}${zipped ? ' zipped' : ''}`}</span></div>
        <div class="card bundle">
          {#each contents as c}
            {@const b = sizeOf(c.file)}
            <div class="bi">
              <Icon name={c.icon} size={14} />
              <span class="bt"><span class="mono">{c.name}</span>{#if c.note}<small>{c.note}</small>{/if}</span>
              <span class="mono sz">{b != null ? fmtBytes(b) : approx(c.est)}</span>
            </div>
          {/each}
        </div>
      </section>
    </div>
  </main>

  <aside>
    <div class="body scroll">
      <div class="sec"><h2>Summary</h2></div>
      <dl class="sum">
        <dt>Zones</dt><dd class="num">{fmtNum(app.zones?.count)}</dd>
        <dt>Columns</dt><dd class="num">{app.columnCount} new + {1 + app.outKeep.length} original</dd>
        <dt>Target year</dt><dd class="num">{app.year}</dd>
        <dt>Allocation</dt><dd>{app.result?.allocation === 'area' ? 'Area-weighted' : 'Block-weighted'}{app.result?.integerized ? ' · whole numbers' : ''}</dd>
        {#if app.result?.vintages.pep}<dt>Scaled by</dt><dd>Pop. Estimates {app.result.vintages.pep}</dd>{/if}
        <dt>QA</dt><dd class:qaw={app.warnings.length > 0} class:qao={!app.warnings.length}>{app.warnings.length ? `${app.warnings.length} warning${app.warnings.length === 1 ? '' : 's'} noted` : 'All checks passed'}</dd>
      </dl>

      {#if formats.includes('shp')}
        <section>
          <h3 class="eyebrow">Shapefile field names</h3>
          {#if shortMap.length}
            <div class="ck"><span class="warn"><Icon name="alert" size={15} /></span><span>{shortMap.length} names are shortened to 10 characters. The data dictionary keeps the full names.</span></div>
            <div class="renames scroll">
              {#each shortMap as m}<div class="mono"><span>{m.full}</span><Icon name="arrow" size={12} /><span>{m.short}</span></div>{/each}
            </div>
          {:else}
            <div class="ck"><span class="ok"><Icon name="check" size={15} /></span><span>All {valueCols.length} names fit in 10 characters</span></div>
          {/if}
        </section>
      {/if}

      <section>
        <div class="sqlh"><h3 class="eyebrow">SQL · open in DuckDB</h3><button class="mini" type="button" aria-label="Copy SQL" title={copied ? 'Copied' : 'Copy'} onclick={copySnippet}><Icon name={copied ? 'check' : 'copy'} size={14} /></button></div>
        <pre class="sql mono">{snippet}</pre>
      </section>

      {#if err}<div class="alert bad"><Icon name="alert" />{err}</div>{/if}
      {#if last}
        <div class="alert ok">
          <Icon name="check" size={15} />
          <span><b class="mono">{last.name}</b><br />{(last.size / 1024 / 1024).toFixed(2)} MB in {(last.ms / 1000).toFixed(1)} s{#each last.notes as n}<br />{n}{/each}</span>
        </div>
      {/if}
    </div>
    <div class="footer col">
      <button class="btn primary lg dl" type="button" disabled={!formats.length || busy || !baseName.trim()} onclick={go}>
        {#if busy}<span class="spin"></span>Writing…{:else}<Icon name="download" size={16} />Download{zipped ? ' bundle' : ''}{/if}
      </button>
      <button class="back" type="button" onclick={() => app.go('review')}>Back to review</button>
    </div>
  </aside>
</div>

<style>
  .sz {
    flex: none;
    min-width: 56px;
    text-align: right;
    font-size: 11px;
    color: var(--muted);
  }
  .rerun {
    margin: 10px 0 0;
    font-size: 12px;
    color: var(--muted2);
  }
  .fmt:disabled {
    opacity: 0.5;
    cursor: not-allowed;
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
    padding: 28px 32px 48px;
    display: flex;
    flex-direction: column;
    gap: 24px;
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
  h2.eyebrow {
    font-size: 11px;
    font-weight: 500;
  }
  .lead {
    margin: 0;
    font-size: 13.5px;
    color: var(--muted2);
  }
  section {
    display: flex;
    flex-direction: column;
    gap: 12px;
  }
  .fmts {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    gap: 10px;
  }
  @media (max-width: 1200px) {
    .fmts {
      grid-template-columns: repeat(2, minmax(0, 1fr));
    }
  }
  div.fmt {
    cursor: pointer;
  }
  .fe.sub {
    display: flex;
    gap: 4px;
  }
  .subf {
    padding: 0 5px;
    border: 1px solid transparent;
    border-radius: 5px;
    background: none;
    color: var(--faint);
    font: inherit;
  }
  .subf[aria-pressed='true'] {
    color: var(--link);
    border-color: color-mix(in srgb, var(--accent) 35%, transparent);
  }
  .optline {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 10px 22px;
    font-size: 13px;
    color: var(--muted);
  }
  .optline label {
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .bhead {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
  }
  .bhead .mono {
    font-size: 12px;
    color: var(--muted2);
  }
  .bt {
    flex: 1;
    min-width: 0;
    display: flex;
    flex-direction: column;
    gap: 2px;
  }
  .bt small {
    font-size: 11.5px;
    color: var(--muted2);
  }
  .sqlh {
    display: flex;
    align-items: center;
    justify-content: space-between;
  }
  .sql {
    margin: 0;
    padding: 12px 14px;
    border: 1px solid var(--line);
    border-radius: 10px;
    background: var(--bg);
    font-size: 11.5px;
    line-height: 1.6;
    color: var(--muted);
    white-space: pre-wrap;
    word-break: break-all;
  }
  .qaw {
    color: var(--warn);
  }
  .qao {
    color: var(--ok);
  }
  .footer.col {
    flex-direction: column;
    align-items: stretch;
    gap: 10px;
  }
  .dl {
    justify-content: center;
    height: 46px;
    font-size: 15px;
  }
  .back {
    align-self: center;
    padding: 2px 6px;
    border: 0;
    background: none;
    color: var(--muted2);
    font-size: 13px;
  }
  .back:hover {
    color: var(--text);
  }
  .fmt {
    display: flex;
    flex-direction: column;
    gap: 4px;
    padding: 14px;
    border: 1px solid var(--line2);
    border-radius: 12px;
    background: var(--card);
    text-align: left;
    color: var(--text);
  }
  .fmt:hover {
    border-color: var(--line5);
  }
  .fmt.on {
    border-color: var(--accent);
    background: var(--accent-soft);
  }
  .fh {
    display: flex;
    justify-content: space-between;
    align-items: center;
  }
  .fn {
    font-weight: 600;
    font-size: 14px;
  }
  .tick {
    width: 18px;
    height: 18px;
    border-radius: 50%;
    display: grid;
    place-items: center;
    background: var(--accent);
    color: var(--on-accent);
  }
  .fe {
    font-size: 11.5px;
    color: var(--link);
  }
  .fb {
    font-size: 12.5px;
    color: var(--muted2);
    line-height: 1.45;
  }
  .grid {
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(280px, 1fr));
    gap: 16px;
  }
  .fld {
    display: flex;
    flex-direction: column;
    gap: 6px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .bundle {
    overflow: hidden;
    gap: 0;
  }
  .bi {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 10px 16px;
    border-bottom: 1px solid var(--line);
    font-size: 12.5px;
    color: var(--muted);
  }
  .bi:last-child {
    border-bottom: 0;
  }
  .bi .mono {
    color: var(--text);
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
  .sum {
    margin: 0;
    display: grid;
    grid-template-columns: auto 1fr;
    gap: 8px 16px;
    font-size: 13px;
  }
  .sum dt {
    color: var(--muted2);
  }
  .sum dd {
    margin: 0;
    text-align: right;
  }
  .ck {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    font-size: 13px;
    line-height: 1.45;
  }
  .ok {
    color: var(--ok);
  }
  .warn {
    color: var(--warn);
  }
  .renames {
    max-height: 180px;
    border: 1px solid var(--line);
    border-radius: 10px;
    padding: 8px 12px;
    display: flex;
    flex-direction: column;
    gap: 4px;
    font-size: 11.5px;
    color: var(--muted);
  }
  .renames div {
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .renames span:last-child {
    color: var(--text);
  }
  .spin {
    width: 14px;
    height: 14px;
    border: 2px solid rgba(0, 0, 0, 0.2);
    border-top-color: var(--on-accent);
    border-radius: 50%;
    animation: spin 0.8s linear infinite;
  }
  @keyframes spin {
    to {
      transform: rotate(360deg);
    }
  }
  .footer {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 22px;
    border-top: 1px solid var(--line);
  }
</style>
