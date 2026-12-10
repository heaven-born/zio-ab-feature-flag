<script>
  import { isReferenced, isStandardBoolean, removeVariation, toStandardBoolean } from './flag.js'
  import JsonInput from './JsonInput.svelte'

  let { config = $bindable(), type } = $props()

  function add() {
    const initial = { boolean: !config.variations.at(-1), string: '', int: 0, double: 0, json: {} }[type] ?? null
    config.variations.push(initial)
  }

  function setNumber(i, text, parse) {
    const n = parse(text)
    if (!Number.isNaN(n)) config.variations[i] = n
  }
</script>

{#if type === 'boolean'}
  <!-- A boolean flag serves false or true: nothing to add, remove or edit -->
  {#if isStandardBoolean(config.variations)}
    <div class="boolean-variations">
      <span class="bool false">false</span>
      <span class="bool true">true</span>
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
      <span class="index">#{i}</span>
      {#if type === 'boolean'}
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
      <button
        class="icon"
        disabled={config.variations.length === 1 || isReferenced(config, i)}
        title={isReferenced(config, i) ? 'In use by a rule, the default rule or the off variation' : 'Remove'}
        onclick={() => removeVariation(config, i)}>✕</button
      >
    </div>
  {/each}
  <button onclick={add}>+ Add variation</button>
</div>
{/if}
