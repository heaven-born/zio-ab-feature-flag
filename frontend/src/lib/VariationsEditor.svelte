<script>
  import { getContext } from 'svelte'
  import { isEnumList, isReferenced, keyFor, isStandardBoolean, removeVariation, toEnumValues, toStandardBoolean, variationColor, formatValue } from './flag.js'
  import JsonInput from './JsonInput.svelte'

  // The variations' colors, as the flag editor resolves them (picked, else the palette's)
  const colorContext = getContext('colors')
  const colorOf = (i) => colorContext?.of(i) ?? variationColor(i)

  /** `values` and `fallback`: an enum's values and the fallback, as the code publishes them. */
  // colorsHref: where the variations' colors are changed (the feature's settings)
  let { config = $bindable(), type, values = [], fallback = null, colorsHref = null } = $props()

  const missing = $derived(values.filter((v) => !config.variations.includes(v)))
  const unknown = $derived(config.variations.filter((v) => !values.includes(v)))

  function add() {
    const initial = { boolean: !config.variations.at(-1), string: '', int: 0, double: 0, json: {} }[type] ?? null
    const keys = config.keys ?? []
    while (keys.length < config.variations.length) keys.push(keyFor(null, null, keys))
    config.keys = [...keys, keyFor(initial, type, keys)]
    config.variations.push(initial)
  }

  const KEY_TITLE = 'The key of this variation: what the SDK reports as its variant, and what rules, experiments and their results name it by. It stays with the variation, whatever its value or position.'

  function setNumber(i, text, parse) {
    const n = parse(text)
    if (!Number.isNaN(n)) config.variations[i] = n
  }
</script>

{#if type === 'enum'}
  <!-- An enum flag serves the enum's values, as the code has them: nothing to add, remove or edit -->
  {#if isEnumList(config.variations, values)}
    <div class="boolean-variations">
      {#each values as value}<span class="bool enum" title="Key: {config.keys?.[config.variations.indexOf(value)] ?? ''}"><span class="swatch" style="background: {colorOf(config.variations.indexOf(value))}"></span>{value}</span>{/each}
      {#if colorsHref && config.variations.length > 0}<a class="small colors-link" href={colorsHref}>Change colors</a>{/if}
    </div>
  {:else}
    <div class="alert warn">
      The variations of this flag, <code>{JSON.stringify(config.variations)}</code>, are not the values of the enum in the
      code, <code>{JSON.stringify(values)}</code>{#if missing.length}: it has no {missing.join(', ')}{/if}{#if unknown.length}{missing.length ? ';' : ':'}
      the code has no {unknown.join(', ')} any more{/if}.
      <button onclick={() => toEnumValues(config, values, fallback)}>Use the values of the code</button>
      keeps what every rule and target serves{#if unknown.length} (what served {unknown.join(', ')} serves {fallback}){/if}.
    </div>
  {/if}
{:else if type === 'boolean'}
  <!-- A boolean flag serves false or true: nothing to add, remove or edit -->
  {#if isStandardBoolean(config.variations)}
    <div class="boolean-variations">
      <span class="bool false" title="Key: {config.keys?.[0] ?? ''}"><span class="swatch" style="background: {colorOf(0)}"></span>false</span>
      <span class="bool true" title="Key: {config.keys?.[1] ?? ''}"><span class="swatch" style="background: {colorOf(1)}"></span>true</span>
      {#if colorsHref && config.variations.length > 0}<a class="small colors-link" href={colorsHref}>Change colors</a>{/if}
    </div>
  {:else}
    <div class="alert warn">
      This boolean flag has the variations <code>{JSON.stringify(config.variations)}</code> (it was made outside the UI).
      <button onclick={() => toStandardBoolean(config)}>Use false and true</button>
      keeps what every rule and target serves.
    </div>
  {/if}
{:else}
<div class="variations">
  {#each config.variations as value, i}
    <div class="variation">
      <span class="index"><span class="swatch" style="background: {colorOf(i)}"></span>#{i}</span>
      {#if type === 'enum'}
  <!-- An enum flag serves the enum's values, as the code has them: nothing to add, remove or edit -->
  {#if isEnumList(config.variations, values)}
    <div class="boolean-variations">
      {#each values as value}<span class="bool enum" title="Key: {config.keys?.[config.variations.indexOf(value)] ?? ''}"><span class="swatch" style="background: {colorOf(config.variations.indexOf(value))}"></span>{value}</span>{/each}
      {#if colorsHref && config.variations.length > 0}<a class="small colors-link" href={colorsHref}>Change colors</a>{/if}
    </div>
  {:else}
    <div class="alert warn">
      The variations of this flag, <code>{JSON.stringify(config.variations)}</code>, are not the values of the enum in the
      code, <code>{JSON.stringify(values)}</code>{#if missing.length}: it has no {missing.join(', ')}{/if}{#if unknown.length}{missing.length ? ';' : ':'}
      the code has no {unknown.join(', ')} any more{/if}.
      <button onclick={() => toEnumValues(config, values, fallback)}>Use the values of the code</button>
      keeps what every rule and target serves{#if unknown.length} (what served {unknown.join(', ')} serves {fallback}){/if}.
    </div>
  {/if}
{:else if type === 'boolean'}
        <select value={String(value)} onchange={(e) => (config.variations[i] = e.currentTarget.value === 'true')}>
          <option value="true">true</option>
          <option value="false">false</option>
        </select>
      {:else if type === 'string'}
        <input value={value} oninput={(e) => (config.variations[i] = e.currentTarget.value)} />
      {:else if type === 'int'}
        <input type="number" step="1" value={value} oninput={(e) => setNumber(i, e.currentTarget.value, (t) => parseInt(t, 10))} />
      {:else if type === 'double'}
        <input type="number" step="any" value={value} oninput={(e) => setNumber(i, e.currentTarget.value, parseFloat)} />
      {:else}
        <JsonInput {value} onchange={(v) => (config.variations[i] = v)} />
      {/if}
      <code class="variant-key" title={KEY_TITLE}>{config.keys?.[i] ?? ''}</code>
      <button
        class="icon"
        disabled={config.variations.length === 1 || isReferenced(config, i)}
        title={isReferenced(config, i) ? 'In use by a rule, the default rule or the off variation' : 'Remove'}
        onclick={() => removeVariation(config, i)}>✕</button
      >
    </div>
  {/each}
  <div class="variations-actions">
    <button onclick={add}>+ Add variation</button>
    {#if colorsHref && config.variations.length > 0}<a class="small colors-link" href={colorsHref}>Change colors</a>{/if}
  </div>
</div>
{/if}
