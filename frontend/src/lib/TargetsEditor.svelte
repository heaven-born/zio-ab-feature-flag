<script>
  import { untrack, getContext } from 'svelte'
  import { keyFields, variationColor, variationLabel } from './flag.js'

  // The variations' colors, as the flag editor resolves them (picked, else the palette's)
  const colorContext = getContext('colors')
  const colorOf = (i) => colorContext?.of(i) ?? variationColor(i)

  /** Individual targets: per variation, the keys that get it. config.targets: [{ variation, values, attribute? }] */
  let { config = $bindable(), fields, type } = $props()

  const keys = $derived(keyFields(fields))
  const split = (text) => text.split(/[\s,]+/).map((v) => v.trim()).filter((v) => v !== '')

  // One attribute for all targets: the feature's key attribute, or the one chosen when it has several
  let attribute = $state(untrack(() => config.targets?.[0]?.attribute ?? ''))
  // The text of each variation's keys, as typed
  let texts = $state(
    untrack(() => config.variations.map((_, i) => (config.targets ?? []).filter((t) => t.variation === i).flatMap((t) => t.values).join(', ')))
  )

  function update() {
    config.targets = texts
      .map((text, variation) => ({ variation, values: split(text), ...(attribute ? { attribute } : {}) }))
      .filter((t) => t.values.length > 0)
  }

  const needsAttribute = $derived(keys.length !== 1)
</script>

{#if keys.length === 0}
  <p class="muted">This feature has no key attribute (a string or int <code>Key</code>), so its contexts cannot be targeted one by one.</p>
{:else}
  {#if needsAttribute}
    <label class="target-by">
      Target by
      <select bind:value={attribute} onchange={update}>
        <option value="">— choose a key attribute —</option>
        {#each keys as f}<option value="{f.kind}.{f.name}">{f.kind}.{f.name}</option>{/each}
      </select>
    </label>
  {:else}
    <p class="muted small">By <code>{keys[0].kind}.{keys[0].name}</code>. Targets come before the rules.</p>
  {/if}
  <div class="targets">
    {#each config.variations as _, i}
      <div class="target">
        <span class="variation-name"><span class="swatch" style="background: {colorOf(i)}"></span>{variationLabel(config.variations, i, type)}</span>
        <input
          value={texts[i] ?? ''}
          oninput={(e) => { texts[i] = e.currentTarget.value; update() }}
          placeholder="keys, separated by commas or spaces"
        />
        <span class="muted small count">{split(texts[i] ?? '').length || ''}</span>
      </div>
    {/each}
  </div>
{/if}
