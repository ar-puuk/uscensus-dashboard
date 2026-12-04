<script lang="ts">
  import Icon from './Icon.svelte'
  let { onclose }: { onclose: () => void } = $props()
  let dlg: HTMLDialogElement
  $effect(() => {
    dlg.showModal()
  })
</script>

<dialog bind:this={dlg} onclose={onclose} onclick={(e) => e.target === dlg && dlg.close()}>
  <div class="head">
    <h2>Methods</h2>
    <button class="btn icon" type="button" aria-label="Close" onclick={() => dlg.close()}><Icon name="x" size={15} /></button>
  </div>
  <div class="body scroll">
    <h3>Where the numbers come from</h3>
    <ul>
      <li><b>Decennial census</b> (Census API, block level): 2010 SF1 or 2020 DHC. Population, group quarters, households, households by size, housing units, and any table you build. By default the last census before your target year; you can pick the other one.</li>
      <li><b>ACS 5-year</b> (Census API, block-group level): the release ending in your target year, e.g. 2020–2024 for 2024, or the latest one before it. Releases up to 2019 use 2010 block groups; from 2020 on, 2020 block groups.</li>
      <li><b>Census blocks</b> (TIGERweb): each block's internal point, population and housing units, for the census used. These need no key.</li>
      <li><b>NCES public schools</b> (EDGE): enrollment by grade and FTE teachers for the school year ending in your target year or the latest before it.</li>
    </ul>
    <h3>How values reach zones</h3>
    <ol>
      <li>Every block of the census used, in the counties your zones cover, is read, and each block joins the zone that contains its internal point. Whole counties are read so block-group shares are complete.</li>
      <li>In a census year, Decennial block counts are summed as they are. In other years, population, group quarters, households, housing units and households by size come from that year's ACS block groups, split to blocks by the census's counts. Census counts used for another year (without a key) can be scaled by county Population Estimates. A variable you build can name a different table for each census and each span of ACS releases; a run reads the census's version in a census year (or ACS there, if you choose so on Year & sources or for that variable), else the ACS version for the year's release, else the census's counts.</li>
      <li>ACS block-group estimates are split to their blocks in proportion to each block's share of the group's weight (households by default; population, housing units or land area per variable), then summed to zones. When the ACS release and the blocks are from different censuses (2020 blocks for a 2017 release, say), each block is first placed in the ACS block group that holds its internal point. Tables published only by tract or county (ACS, and census tables such as PCT12; every ACS table before 2013) are split the same way over each tract's or county's blocks. The Variables step flags these, and tables the year's release does not have.</li>
      <li>Schools are counted in the zone that holds their location.</li>
    </ol>
    <h3>Checks</h3>
    <ul>
      <li><b>Control totals</b> compare the zone sum with all blocks and schools in the counties read; a low share means data sits outside your zones.</li>
      <li><b>Parts add up</b>: for variables that split a whole table, each zone's columns must sum to the table total.</li>
      <li><b>Unallocated</b>: block groups whose blocks all have zero weight cannot be split; their amount is reported.</li>
    </ul>
    <h3>Limits</h3>
    <ul>
      <li>ACS estimates carry margins of error, which grow for small zones. Splitting assumes a characteristic is spread like the weight inside each block group.</li>
      <li>Zones that cut through blocks get whole blocks, by internal point. MAZ-sized zones smaller than blocks will see zeros.</li>
    </ul>
    <p class="fine">This product uses the Census Bureau Data API but is not endorsed or certified by the Census Bureau.</p>
  </div>
</dialog>

<style>
  dialog {
    width: min(680px, calc(100% - 32px));
    max-height: min(760px, calc(100% - 64px));
    padding: 0;
    border: 1px solid var(--line3);
    border-radius: 16px;
    background: var(--panel);
    color: var(--text);
    box-shadow: var(--shadow);
    display: flex;
    flex-direction: column;
  }
  dialog::backdrop {
    background: rgba(0, 0, 0, 0.45);
    backdrop-filter: blur(2px);
  }
  .head {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 16px 20px;
    border-bottom: 1px solid var(--line);
  }
  h2 {
    margin: 0;
    font-size: 16px;
  }
  .body {
    padding: 8px 24px 24px;
    font-size: 13.5px;
    line-height: 1.6;
    color: var(--text2);
  }
  h3 {
    margin: 18px 0 6px;
    font-size: 13px;
    color: var(--text);
  }
  ul,
  ol {
    margin: 0;
    padding-left: 20px;
    display: flex;
    flex-direction: column;
    gap: 6px;
  }
  b {
    color: var(--text);
    font-weight: 500;
  }
  .fine {
    margin: 20px 0 0;
    font-size: 12px;
    color: var(--faint);
  }
</style>
