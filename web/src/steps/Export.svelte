<script lang="ts">
  import Icon from '../components/Icon.svelte'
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
      return { icon: 'file' as const, name: f === 'shp' ? `${baseName}.shp .shx .dbf .prj .cpg` : `${baseName}.${x.ext}`, note: x.label, file: f === 'shp' ? `${baseName}.shp` : `${baseName}.${x.ext}` }
    }),
    ...(app.parentField ? [{ icon: 'table' as const, name: rollName, note: `Totals by ${app.parentField}`, file: rollName }] : []),
    ...(docs
      ? [
          { icon: 'book' as const, name: 'data_dictionary.csv', note: 'Field, label, source table, formula, method', file: 'data_dictionary.csv' },
          { icon: 'book' as const, name: 'methods.md', note: 'Sources, allocation and QA results, ready to cite', file: 'methods.md' },
          { icon: 'refresh' as const, name: 'recipe.json', note: 'Open it here to repeat the run next year', file: 'recipe.json' },
        ]
      : []),
  ])

  function toggle(f: ExportFormat) {
    formats = formats.includes(f) ? formats.filter((x) => x !== f) : [...formats, f]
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
          {#each FORMATS as f}
            {@const on = formats.includes(f.id)}
            <button type="button" class="fmt" class:on aria-pressed={on} onclick={() => toggle(f.id)}>
              <span class="fh"><span class="fn">{f.label}</span>{#if on}<span class="tick"><Icon name="check" size={12} /></span>{/if}</span>
              <span class="mono fe">.{f.id === 'shp' ? 'zip' : f.ext}</span>
              <span class="fb">{f.blurb}</span>
            </button>
          {/each}
          <button type="button" class="fmt" disabled title="No browser library writes file geodatabases yet">
            <span class="fh"><span class="fn">File geodatabase</span><span class="badge">Planned</span></span>
            <span class="mono fe">.gdb.zip</span>
            <span class="fb">For ArcGIS Pro. Use GeoPackage meanwhile: ArcGIS Pro opens it directly.</span>
          </button>
        </div>
      </section>

      <section class="opts">
        <h2 class="eyebrow">Options</h2>
        <div class="grid">
          <label class="fld">
            Coordinate system
            <select class="select" bind:value={crs} disabled={!anyCrs}>
              <option value="source">Same as upload · {srcLabel}</option>
              <option value="wgs84">WGS 84 · EPSG:4326</option>
            </select>
            {#if formats.some((f) => f === 'geojson' || f === 'kml')}<small>GeoJSON and KML are always WGS 84.</small>{/if}
          </label>
          <label class="fld">
            File name
            <input class="input mono" bind:value={baseName} />
          </label>
          <label class="fld">
            Decimal places for estimates
            <select class="select" bind:value={decimals}>
              {#each [0, 1, 2, 3, 4] as d}<option value={d}>{d}{d === 0 ? ' (whole numbers)' : ''}</option>{/each}
            </select>
            <small>ACS values are split to blocks, so they are fractional. Counts that are always whole stay integers.</small>
          </label>
          <div class="fld">
            Documentation
            <div class="tog">
              <button type="button" class="switch" role="switch" aria-checked={docs} aria-label="Include documentation" onclick={() => (docs = !docs)}><span></span></button>
              <span>Data dictionary, methods and recipe</span>
            </div>
          </div>
        </div>
      </section>

      <section class="card bundle">
        <div class="bh"><span>{zipped ? 'Bundle' : 'File'}</span><span class="mono">{outName}</span></div>
        {#each contents as c}
          {@const b = sizeOf(c.file)}
          <div class="bi"><Icon name={c.icon} size={14} /><span class="mono">{c.name}</span><span class="bn">{c.note}</span>{#if b != null}<span class="mono sz">{fmtBytes(b)}</span>{/if}</div>
        {/each}
        {#if last}<div class="bf mono">Last download: {last.name} · {fmtBytes(last.size)}{zipped ? ' zipped' : ''}</div>{/if}
      </section>

      <section class="card sqlp">
        <div class="bh"><span>Open in DuckDB</span><button class="btn sm ghost" type="button" onclick={copySnippet}><Icon name={copied ? 'check' : 'copy'} size={14} />{copied ? 'Copied' : 'Copy'}</button></div>
        <pre class="mono">{snippet}</pre>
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
        <dt>QA</dt><dd>{app.warnings.length ? `${app.warnings.length} warning${app.warnings.length === 1 ? '' : 's'} noted` : 'All checks passed'}</dd>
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

      {#if err}<div class="alert bad"><Icon name="alert" />{err}</div>{/if}
      {#if last}
        <div class="alert ok">
          <Icon name="check" size={15} />
          <span><b class="mono">{last.name}</b><br />{(last.size / 1024 / 1024).toFixed(2)} MB in {(last.ms / 1000).toFixed(1)} s{#each last.notes as n}<br />{n}{/each}</span>
        </div>
      {/if}
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={() => app.go('review')}>Back to review</button>
      <button class="btn primary" type="button" disabled={!formats.length || busy || !baseName.trim()} onclick={go}>
        {#if busy}<span class="spin"></span>Writing…{:else}<Icon name="download" size={16} />Download{zipped ? ' bundle' : ''}{/if}
      </button>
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
  .bf {
    padding: 8px 14px 10px;
    font-size: 11.5px;
    color: var(--faint);
  }
  .sqlp pre {
    margin: 0;
    padding: 10px 14px 14px;
    font-size: 12px;
    line-height: 1.6;
    color: var(--muted);
    white-space: pre-wrap;
    word-break: break-all;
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
    grid-template-columns: repeat(auto-fill, minmax(200px, 1fr));
    gap: 10px;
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
  .fld small {
    font-size: 12px;
    color: var(--faint);
    line-height: 1.45;
  }
  .tog {
    display: flex;
    align-items: center;
    gap: 10px;
    height: 38px;
    color: var(--text);
    font-size: 13px;
  }
  .bundle {
    overflow: hidden;
    gap: 0;
  }
  .bh {
    display: flex;
    align-items: center;
    justify-content: space-between;
    padding: 12px 16px;
    border-bottom: 1px solid var(--line);
    font-size: 13px;
    font-weight: 600;
  }
  .bh .mono {
    font-weight: 400;
    color: var(--link);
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
  .bn {
    margin-left: auto;
    color: var(--faint);
    text-align: right;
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
