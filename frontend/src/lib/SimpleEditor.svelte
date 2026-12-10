<script>
  import { variationLabel } from './flag.js'
  import RuleEditor from './RuleEditor.svelte'
  import ServeEditor from './ServeEditor.svelte'

  /** The Basic and A/B modes: who the flag is about (everyone, or the contexts that match a condition), what they
    * get (Basic: one variation; A/B: a split), and what everyone else gets: what the flag serves when off.
    * The config is of that shape (modes.js fits), and stays so. */
  let { config = $bindable(), mode, type, env, service, feature, fields, segments, nextKey } = $props()

  const boolean = $derived(type === 'boolean')
  const audience = $derived(config.rules.length === 1 ? 'matching' : 'everyone')
  let lastRule = null // the condition, back if one switches to everyone and back

  function setAudience(value) {
    if (value === audience) return
    if (value === 'matching') {
      const { variation, rollout } = config.fallthrough
      const rule = lastRule?.rule ?? ''
      config.rules = [{ _key: nextKey(), rule, ...(rollout ? { rollout } : { variation }) }]
      config.fallthrough = { variation: config.offVariation }
    } else {
      const [rule] = config.rules
      lastRule = rule
      config.fallthrough = rule.rollout ? { rollout: rule.rollout } : { variation: rule.variation }
      config.rules = []
    }
  }

  const treatment = $derived(config.rules[0] ?? config.fallthrough)

  function setOther(index) {
    config.offVariation = index
    if (config.rules.length === 1) config.fallthrough = { variation: index }
  }
</script>

<div class="simple">
  <div class="audience">
    <span class="label">{mode === 'ab' ? 'Test on' : boolean ? 'On for' : 'For'}</span>
    <label class="radio">
      <input type="radio" checked={audience === 'everyone'} onchange={() => setAudience('everyone')} />
      everyone
    </label>
    <label class="radio">
      <input type="radio" checked={audience === 'matching'} onchange={() => setAudience('matching')} />
      only the contexts that match
    </label>
  </div>

  {#if audience === 'matching'}
    {#key config.rules[0]._key}
      <RuleEditor bare bind:rule={config.rules[0]} {env} {service} {feature} {fields} variations={config.variations} {segments} />
    {/key}
  {/if}

  {#if mode === 'ab'}
    <div class="serve-line split">
      <span class="label">Split</span>
      {#if config.rules.length === 1}
        <ServeEditor rolloutOnly bind:serve={config.rules[0]} variations={config.variations} {fields} />
      {:else}
        <ServeEditor rolloutOnly bind:serve={config.fallthrough} variations={config.variations} {fields} />
      {/if}
    </div>
    <p class="muted small">
      Each context gets the same variation every time: it is picked from the hash of its key (or the attribute to
      bucket by). Experiment: evaluations report <code>inExperiment</code>, for the test's analytics.
    </p>
  {:else if !boolean}
    <div class="serve-line">
      <span class="label">Serve</span>
      <select value={treatment.variation} onchange={(e) => (treatment.variation = Number(e.currentTarget.value))}>
        {#each config.variations as _, i}<option value={i}>{variationLabel(config.variations, i)}</option>{/each}
      </select>
    </div>
  {/if}

  {#if boolean && mode === 'basic'}
    <p class="muted small">
      {audience === 'everyone' ? 'Everyone gets true while the flag is on, false while it is off.'
        : 'The contexts that match get true while the flag is on; everyone else, and everyone while it is off, gets false.'}
    </p>
  {:else}
    <div class="serve-line">
      <span class="label">{audience === 'everyone' ? 'When off' : 'Everyone else, and when off'}</span>
      <select value={config.offVariation} onchange={(e) => setOther(Number(e.currentTarget.value))}>
        {#each config.variations as _, i}<option value={i}>{variationLabel(config.variations, i)}</option>{/each}
      </select>
    </div>
  {/if}
</div>
