<script>
  import { getContext } from 'svelte'
  import { formatValue, variationColor, variationLabel } from './flag.js'
  import JsonLink from './JsonLink.svelte'

  /** A variation by its color and label (#1 grid), the color as the page resolves it (context 'colors'). */
  let { variations, index, type } = $props()
  const colors = getContext('colors')
</script>

<!-- A JSON variation: #2 and a link to its value; others: the label, the full value as a title when cut -->
{#if type === 'json' && index < variations.length}
  <span class="variation-name"><span class="swatch" style="background: {colors?.of(index) ?? variationColor(index)}"></span>#{index}&nbsp;<JsonLink
    value={variations[index]} /></span>
{:else}
  <span class="variation-name" title={index < variations.length ? formatValue(variations[index]) : undefined}><span class="swatch"
    style="background: {colors?.of(index) ?? variationColor(index)}"></span>{variationLabel(variations, index, type)}</span>
{/if}
