<script>
  import { PALETTE } from './flag.js'

  /** The color of a variation, with a palette to pick another: the colors other variations have are not offered
    * (no two share one). `color`: its color now; `taken`: the others'; `onpick(color)`. */
  let { color, taken = [], onpick, disabled = false } = $props()

  let open = $state(false)
  let root = $state()
  const isTaken = (c) => taken.some((t) => t?.toLowerCase() === c.toLowerCase())

  function pick(c) {
    open = false
    if (c.toLowerCase() !== color?.toLowerCase()) onpick(c)
  }
</script>

<svelte:window onclick={(e) => open && !root?.contains(e.target) && (open = false)} />

<span class="color-picker" bind:this={root}>
  <button class="swatch-button" style="background: {color}" {disabled} title="Its color: pick another"
    aria-label="Pick a color" onclick={() => (open = !open)}></button>
  {#if open}
    <div class="palette" role="listbox">
      {#each PALETTE as c}
        <button class="swatch-button" class:current={c.toLowerCase() === color?.toLowerCase()} style="background: {c}"
          disabled={isTaken(c)} title={isTaken(c) ? 'Another variation has it' : c} aria-label={c} onclick={() => pick(c)}></button>
      {/each}
    </div>
  {/if}
</span>
