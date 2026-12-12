<script>
  import { getContext } from 'svelte'
  import { variationColor, variationLabel } from './flag.js'

  /** A variation by its color and label (#1 grid), the color as the page resolves it (context 'colors'). */
  let { variations, index, type } = $props()
  const colors = getContext('colors')
</script>

<span class="variation-name"><span class="swatch" style="background: {colors?.of(index) ?? variationColor(index)}"></span>{variationLabel(variations, index, type)}</span>
