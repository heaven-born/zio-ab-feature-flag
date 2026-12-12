<script>
  import JsonEye from './JsonEye.svelte'
  import VariationTag from './VariationTag.svelte'
  import { getContext } from 'svelte'
  import { TOTAL_WEIGHT, bucketFields, keyField, variationLabel, variationColor, formatValue } from './flag.js'

  // The variations' colors, as the flag editor resolves them (picked, else the palette's)
  const colorContext = getContext('colors')
  const colorOf = (i) => colorContext?.of(i) ?? variationColor(i)

  /** What a rule or the default rule serves: { variation } or { rollout }.
    * part: 'choice' (the radios and the variation), 'rollout' (the percentages, when a rollout) or both.
    * footer: shown at the bottom of the rollout box (the experiment on it). locked: an experiment runs on it, so what it
    * serves stays. */
  let { serve = $bindable(), variations, fields, type, part = 'both', footer = null, locked = false } = $props()
  const lockedTitle = 'An experiment runs on this rule: stop it to change it'

  const key = $derived(keyField(fields))

  function evenWeights() {
    const n = variations.length
    const base = Math.floor(TOTAL_WEIGHT / n)
    return variations.map((_, i) => ({ variation: i, weight: base + (i === 0 ? TOTAL_WEIGHT - base * n : 0) }))
  }

  // The rollout left for one variation: switching back brings it back as it was (shares, Bucket by, seed...)
  let lastRollout = null

  function toRollout() {
    if (serve.rollout) return
    const fits = lastRollout && lastRollout.weights.every((w) => w.variation < variations.length)
    serve.rollout = fits ? lastRollout : { weights: evenWeights(), experiment: false }
    delete serve.variation
  }

  /** Back to one variation: the one with the largest share of the rollout. */
  function toVariation() {
    if (!serve.rollout) return
    const top = serve.rollout.weights.reduce((a, b) => (b.weight > a.weight ? b : a), { variation: 0, weight: -1 })
    lastRollout = $state.snapshot(serve.rollout)
    serve.variation = top.variation
    delete serve.rollout
  }

  // One variation served is a split of 100% to it
  const weights = $derived(
    serve.rollout ? serve.rollout.weights : [{ variation: serve.variation ?? 0, weight: TOTAL_WEIGHT }]
  )
  const weightOf = (i) => weights.find((w) => w.variation === i)?.weight ?? 0

  const shares = $derived(variations.map((_, i) => weightOf(i)))

  function setShares(next) {
    serve.rollout.weights = next.map((weight, variation) => ({ variation, weight }))
  }

  /** A share typed in. With two variations the other one makes up 100%; with more, the others stay as they are
    * (nothing moves by surprise): the total says what is left, and `restTo` puts it on one of them. */
  let lastSet = $state(null)
  function setWeight(i, percent) {
    const next = [...shares]
    next[i] = Math.min(TOTAL_WEIGHT, Math.max(0, Math.round(Number(percent || 0) * (TOTAL_WEIGHT / 100))))
    if (next.length === 2) {
      next[1 - i] = TOTAL_WEIGHT - next[i]
      if (next[1 - i] !== shares[1 - i]) flash(1 - i)
    }
    lastSet = i
    setShares(next)
  }

  // Where what is left (or too much) goes: the first variation, other than the one just set, that can take it
  const rest = $derived(TOTAL_WEIGHT - shares.reduce((a, b) => a + b, 0))
  const restTo = $derived(rest === 0 ? null : shares.findIndex((w, j) => j !== lastSet && w + rest >= 0))
  function putRest() {
    const next = [...shares]
    next[restTo] += rest
    flash(restTo)
    setShares(next)
  }

  // Common shares, in one click next to each variation (rolling one out step by step): with two variations the other
  // takes the rest, with more the total says what is left
  const STEPS = [1, 5, 10, 25, 50, 100]


  // The shares that changed (the one set, the ones that adjusted to keep 100%) light up for a moment
  // (while sliding, until it stops)
  let flashing = $state([])
  const timers = {}
  function flash(j) {
    if (!flashing.includes(j)) flashing = [...flashing, j]
    clearTimeout(timers[j])
    timers[j] = setTimeout(() => (flashing = flashing.filter((k) => k !== j)), 500)
  }

  function setBucketBy(value) {
    if (value) serve.rollout.bucketBy = value
    else delete serve.rollout.bucketBy
  }



</script>

<!-- A percentage rollout between the variations, or one variation (picked in the list) -->
<div class="serve">
  {#if part !== 'rollout'}
  <fieldset class="lockable inline" disabled={locked} title={locked ? lockedTitle : ''}>
  <!-- A rollout needs two variations to split between -->
  <div class="segmented serve-choice">
    <button class:active={!!serve.rollout} onclick={toRollout} disabled={variations.length < 2 && !serve.rollout}
      title={variations.length < 2 ? 'Add a second variation to split between' : 'Split the contexts between variations'}>Percentage rollout</button>
    <button class:active={!serve.rollout} onclick={toVariation} title="Serve everyone here one variation">One variation</button>
  </div>
  {#if !serve.rollout}
    <!-- The color of the variation served, in the closed list (an open native list cannot show colors) -->
    <span class="colored-select">
      <span class="swatch" style="background: {colorOf(serve.variation ?? 0)}"></span>
      <select value={serve.variation ?? 0} onchange={(e) => (serve.variation = Number(e.currentTarget.value))}
        title={type === 'string' ? formatValue(variations[serve.variation ?? 0]) : undefined}>
        {#each variations as _, i}<option value={i}>{variationLabel(variations, i, type)}</option>{/each}
      </select>
    </span>
    {#if type === 'json'}<JsonEye value={variations[serve.variation ?? 0]} />{/if}
  {/if}
  </fieldset>
  {/if}

  {#if part !== 'choice' && serve.rollout}
    {@const total = weights.reduce((sum, w) => sum + w.weight, 0)}
    <div class="rollout">
      <fieldset class="lockable" disabled={locked} title={locked ? lockedTitle : ''}>
      <div class="share-bar" aria-hidden="true">
        {#each variations as _, i}
          {#if weightOf(i) > 0}
            <div style="width: {(weightOf(i) * 100) / Math.max(total, TOTAL_WEIGHT)}%; background: {colorOf(i)}"
              title="{type === 'json' ? `#${i} json` : `#${i} ${formatValue(variations[i])}`}: {weightOf(i) / (TOTAL_WEIGHT / 100)}%"></div>
          {/if}
        {/each}
      </div>
      <!-- One grid for all the variations: their names take the room of the longest, the buttons line up -->
      <div class="weights">
      {#each variations as _, i}
        <div class="weight" class:flash={flashing.includes(i)}>
          <input type="number" min="0" max="100" step="0.001" value={weightOf(i) / (TOTAL_WEIGHT / 100)}
            onchange={(e) => setWeight(i, e.currentTarget.value)} />
          <span class="pct">%</span>
          <VariationTag {variations} index={i} {type} />
          {#if !locked}
            <div class="segmented steps">
              {#each STEPS as step}
                <button class:active={weightOf(i) === step * (TOTAL_WEIGHT / 100)} onclick={() => setWeight(i, step)}>{step}%</button>
              {/each}
            </div>
          {/if}
        </div>
      {/each}
      </div>
      <div class="rollout-total">
        <span class:bad={total !== TOTAL_WEIGHT}>
          Total {total / 1000}%{#if rest > 0}{' '}({rest / 1000}% left){:else if rest < 0}{' '}({-rest / 1000}% too much){/if}
        </span>
        {#if restTo != null && restTo >= 0}
          <button class="link" onclick={putRest}>{rest > 0 ? 'put the rest on' : 'take it from'} {variationLabel(variations, restTo, type)}</button>
        {/if}
        <button class="link" onclick={() => (serve.rollout.weights = evenWeights())}>split evenly</button>
      </div>
      </fieldset>
      {#if serve.rollout}
      {@const unitLabel = serve.rollout.bucketBy ?? (key ? `${key.kind}.${key.name}` : 'the key')}
      <div class="rollout-options">
        <details class="bucketing">
          <summary class="muted small">by {unitLabel}</summary>
        <label title={locked ? lockedTitle : ''}>
          Bucket by
          <select value={serve.rollout.bucketBy ?? ''} disabled={locked} onchange={(e) => setBucketBy(e.currentTarget.value)}>
            <option value="">{key ? `key attribute (${key.kind}.${key.name})` : '— choose a field —'}</option>
            {#each bucketFields(fields) as f}<option value="{f.kind}.{f.name}">{f.kind}.{f.name} · {f.type}</option>{/each}
          </select>
        </label>
        </details>
      </div>
      {/if}
      {#if footer}<div class="rollout-footer">{@render footer()}</div>{/if}
    </div>
  {/if}
</div>
