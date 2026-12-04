<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import { app } from '../lib/state.svelte'

  let dragging = $state(false)
  let recipeInput: HTMLInputElement

  function onDrop(e: DragEvent) {
    e.preventDefault()
    dragging = false
    const files = [...(e.dataTransfer?.files ?? [])]
    const recipe = files.find((f) => f.name.toLowerCase().endsWith('recipe.json'))
    if (recipe) app.openRecipe(recipe)
    const layers = files.filter((f) => f !== recipe)
    if (layers.length) app.loadZones(layers)
  }

  const SOURCES = [
    { color: '#6AA9E0', name: 'ACS 5-year', geo: 'block group', text: 'Income, vehicles, workers, language, poverty, race and ethnicity, or any other ACS table you build' },
    { color: '#A9C7E8', name: 'Decennial 2010 · 2020', geo: 'block', text: 'Population, group quarters, households by size, housing units; exact block counts from the last census' },
    { color: '#E8B07A', name: 'TIGERweb blocks', geo: 'block', text: 'Block internal points and counts for 2010 and 2020. Population and housing units work without a key' },
    { color: '#5BD49B', name: 'NCES CCD · PSS · IPEDS', geo: 'point', text: 'Public K–12 enrollment by grade band and teachers; private schools and colleges counted by location' },
    { color: '#C9A3E8', name: 'Equity, EJScreen method', geo: 'block group', text: 'People of color, low income, limited English, less than high school, unemployment and the demographic index, rebuilt from ACS' },
  ]
</script>

<div class="wrap">
  <main ondragover={(e) => { e.preventDefault(); dragging = true }} ondragleave={() => (dragging = false)} ondrop={onDrop}>
    <div class="hero">
      <div class="head">
        <span class="pill">ACS · Decennial 2010–2020 · Pop. Estimates · TIGERweb · NCES</span>
        <h1>Bring your zones.<br />Get them back full of data.</h1>
        <p>
          Drop a TAZ or MAZ layer, choose a year, and get the socioeconomic inputs your model needs: apportioned to every zone, checked against
          control totals, exported to the format your GIS opens.
        </p>
      </div>
      <label class="drop" class:dragging class:busy={app.zonesBusy}>
        <span class="ic">
          {#if app.zonesBusy}<span class="spin"></span>{:else}<Icon name="upload" size={24} />{/if}
        </span>
        <span class="t">
          <span class="big">{app.zonesBusy ? 'Reading your zones…' : 'Drop your zone layer here'}</span>
          <span class="small">or <u>browse files</u> · read locally, never uploaded</span>
        </span>
        <span class="exts mono">
          {#each ['.zip (shp)', '.gpkg', '.geojson', '.fgb', '.parquet', '.kml'] as x}<span>{x}</span>{/each}
        </span>
        <input
          type="file"
          multiple
          accept=".zip,.shp,.shx,.dbf,.prj,.cpg,.gpkg,.geojson,.json,.fgb,.parquet,.geoparquet,.kml"
          disabled={app.zonesBusy}
          onchange={(e) => app.loadZones([...(e.currentTarget.files ?? [])])}
        />
      </label>
      {#if app.zonesError}
        <div class="alert bad"><Icon name="alert" />{app.zonesError}</div>
      {/if}
      <div class="actions">
        <button class="btn lg" type="button" onclick={() => app.loadSample()} disabled={app.zonesBusy}><Icon name="pin" size={15} />Try sample zones</button>
        <button class="btn lg ghost" type="button" onclick={() => recipeInput.click()}><Icon name="refresh" size={15} />Open a saved recipe</button>
        <input bind:this={recipeInput} type="file" accept=".json,application/json" hidden onchange={(e) => e.currentTarget.files?.[0] && app.openRecipe(e.currentTarget.files[0])} />
      </div>
      <p class="sample-note">The sample is the 251 census tracts of Salt Lake County, Utah, numbered as TAZs.</p>
    </div>
  </main>

  <aside>
    <div class="sec">
      <h2>What gets filled in</h2>
      <p class="lead">Fetched live for the counties your zones cover, at each source's finest public geography.</p>
    </div>
    <ul class="srcs">
      {#each SOURCES as s}
        <li>
          <span class="sw" style:background={s.color}></span>
          <span class="b">
            <span class="n">{s.name}<span class="mono g">{s.geo}</span></span>
            <span class="d">{s.text}</span>
          </span>
        </li>
      {/each}
    </ul>
    <p class="later"><b>Planned:</b> LEHD LODES jobs, County Business Patterns, CTPP, and the archived CEJST and EJScreen layers.</p>
    <div class="sec">
      <h2 class="sm">How it works</h2>
      <ol class="how">
        <li><span class="mono">01</span><span>Your file is read with DuckDB spatial in this tab. Geometry is validated and reprojected.</span></li>
        <li><span class="mono">02</span><span>Census blocks in your counties are matched to zones by their internal point.</span></li>
        <li><span class="mono">03</span><span>Block-group ACS estimates are split to blocks by the last census’s households (or by area, if you choose); block counts are exact and can be scaled to the target year.</span></li>
        <li><span class="mono">04</span><span>Totals are checked against the source, then written to GeoPackage, Shapefile, GeoParquet and more.</span></li>
      </ol>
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
    align-items: center;
    justify-content: center;
    padding: 48px 32px;
    background-color: var(--canvas);
    background-image: radial-gradient(var(--dot) 1px, transparent 1px);
    background-size: 22px 22px;
  }
  .hero {
    width: 100%;
    max-width: 640px;
    display: flex;
    flex-direction: column;
    gap: 24px;
  }
  .head {
    display: flex;
    flex-direction: column;
    gap: 12px;
    text-align: center;
    align-items: center;
  }
  .pill {
    display: inline-flex;
    align-items: center;
    height: 26px;
    padding: 0 10px;
    border: 1px solid var(--line3);
    border-radius: 999px;
    font-size: 12px;
    color: var(--muted);
    background: var(--bg);
  }
  h1 {
    margin: 0;
    font-size: 44px;
    line-height: 1.05;
    letter-spacing: -0.03em;
    font-weight: 600;
    text-wrap: balance;
  }
  .head p {
    margin: 0;
    max-width: 520px;
    font-size: 16px;
    line-height: 1.55;
    color: var(--muted);
    text-wrap: pretty;
  }
  .drop {
    position: relative;
    display: flex;
    flex-direction: column;
    align-items: center;
    gap: 16px;
    padding: 40px 32px;
    border: 1.5px dashed var(--line5);
    border-radius: 18px;
    background: var(--overlay);
    cursor: pointer;
    text-align: center;
    transition:
      border-color 0.15s,
      background 0.15s;
  }
  .drop:hover,
  .drop.dragging {
    border-color: var(--accent);
  }
  .drop.dragging {
    background: var(--accent-soft);
  }
  .drop input {
    position: absolute;
    inset: 0;
    opacity: 0;
    cursor: pointer;
  }
  .drop.busy {
    cursor: progress;
  }
  .ic {
    width: 52px;
    height: 52px;
    border-radius: 14px;
    display: grid;
    place-items: center;
    background: var(--accent-soft);
    color: var(--accent);
  }
  .t {
    display: flex;
    flex-direction: column;
    gap: 6px;
  }
  .big {
    font-size: 17px;
    font-weight: 500;
  }
  .small {
    font-size: 13.5px;
    color: var(--muted2);
  }
  .small u {
    color: var(--link);
    text-underline-offset: 3px;
  }
  .exts {
    display: flex;
    flex-wrap: wrap;
    gap: 6px;
    justify-content: center;
    font-size: 11.5px;
    color: var(--muted);
  }
  .exts span {
    padding: 3px 8px;
    border-radius: 6px;
    background: var(--raised);
  }
  .actions {
    display: flex;
    flex-wrap: wrap;
    justify-content: center;
    gap: 10px;
  }
  .sample-note {
    margin: -10px 0 0;
    text-align: center;
    font-size: 12px;
    color: var(--faint);
  }
  .spin {
    width: 22px;
    height: 22px;
    border: 2px solid var(--accent-soft2);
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
    overflow-y: auto;
    display: flex;
    flex-direction: column;
    gap: 20px;
    padding: 22px;
    border-left: 1px solid var(--line);
    background: var(--panel);
  }
  .sec {
    display: flex;
    flex-direction: column;
    gap: 6px;
  }
  h2 {
    margin: 0;
    font-size: 15px;
    font-weight: 600;
  }
  h2.sm {
    font-size: 13px;
    color: var(--muted);
  }
  .lead {
    margin: 0;
    font-size: 13px;
    color: var(--muted2);
    line-height: 1.5;
  }
  .srcs {
    flex: none;
    list-style: none;
    margin: 0;
    padding: 0;
    border: 1px solid var(--line);
    border-radius: 12px;
    overflow: hidden;
  }
  .srcs li {
    display: flex;
    gap: 12px;
    padding: 14px;
    border-bottom: 1px solid var(--line);
  }
  .srcs li:last-child {
    border-bottom: 0;
  }
  .sw {
    width: 8px;
    height: 8px;
    margin-top: 6px;
    border-radius: 2px;
    flex: none;
  }
  .b {
    display: flex;
    flex-direction: column;
    gap: 3px;
    flex: 1;
  }
  .n {
    display: flex;
    justify-content: space-between;
    gap: 8px;
    font-size: 13.5px;
    font-weight: 500;
  }
  .g {
    font-size: 11.5px;
    color: var(--faint);
    font-weight: 400;
  }
  .d {
    font-size: 12.5px;
    color: var(--muted2);
    line-height: 1.45;
  }
  .later {
    margin: -8px 0 0;
    font-size: 12.5px;
    color: var(--muted2);
    line-height: 1.5;
  }
  .later b {
    color: var(--muted);
    font-weight: 500;
  }
  .how {
    margin: 4px 0 0;
    padding: 0;
    list-style: none;
    display: flex;
    flex-direction: column;
    gap: 12px;
    font-size: 13px;
    color: var(--muted);
    line-height: 1.45;
  }
  .how li {
    display: flex;
    gap: 10px;
  }
  .how .mono {
    color: var(--faint);
  }
  @media (max-width: 700px) {
    h1 {
      font-size: 32px;
    }
  }
</style>
