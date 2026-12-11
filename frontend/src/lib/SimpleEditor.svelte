<script>
  import { variationLabel } from './flag.js'
  import RuleEditor from './RuleEditor.svelte'

  /** The Basic mode: who the flag is about (everyone, or the contexts that match a condition), the variation they
    * get, and what everyone else gets. What the flag serves when off is set beside its switch. The config is of
    * that shape (modes.js fits), and stays so. */
  let { config = $bindable(), type, project, env, feature, fields, segments, nextKey } = $props()

  const boolean = $derived(type === 'boolean')
  const audience = $derived(config.rules.length === 1 ? 'matching' : 'everyone')
  let lastRule = null // the condition, back if one switches to everyone and back

  function setAudience(value) {
    if (value === audience) return
    if (value === 'matching') {
      const { variation } = config.fallthrough
      const rule = lastRule?.rule ?? ''
      config.rules = [{ _key: nextKey(), rule, variation }]
      config.fallthrough = { variation: boolean ? 0 : config.offVariation }
    } else {
      const [rule] = config.rules
      lastRule = rule
      config.fallthrough = { variation: rule.variation }
      config.rules = []
    }
  }

  const treatment = $derived(config.rules[0] ?? config.fallthrough)
</script>

<!-- Everyone, or (unchecked) only the contexts that match the condition below -->
<h2 class="who-gets">
  {#if boolean}Who gets <span class="bool true" title="The variation the flag serves them">true</span>
  {:else}Who gets
    <select class="heading-select" value={treatment.variation}
      onchange={(e) => (treatment.variation = Number(e.currentTarget.value))}>
      {#each config.variations as _, i}<option value={i}>{variationLabel(config.variations, i, type)}</option>{/each}
    </select>
  {/if}
  <label class="everyone" title="Unchecked: only the contexts that match the condition">
    <input type="checkbox" checked={audience === 'everyone'}
      onchange={(e) => setAudience(e.currentTarget.checked ? 'everyone' : 'matching')} />
    everyone
  </label>
</h2>

<div class="simple">

  {#if audience === 'matching'}
    {#key config.rules[0]._key}
      <RuleEditor bare bind:rule={config.rules[0]} {project} {env} {feature} {fields} variations={config.variations} {segments} />
    {/key}
  {/if}

  {#if boolean}
    <p class="muted small">
      {audience === 'everyone' ? 'Everyone gets true.' : 'The contexts that match get true; everyone else gets false.'}
    </p>
  {:else if audience === 'matching'}
    <div class="serve-line">
      <span class="label">Everyone else</span>
      <select value={config.fallthrough.variation}
        onchange={(e) => (config.fallthrough = { variation: Number(e.currentTarget.value) })}>
        {#each config.variations as _, i}<option value={i}>{variationLabel(config.variations, i, type)}</option>{/each}
      </select>
    </div>
  {/if}
</div>
