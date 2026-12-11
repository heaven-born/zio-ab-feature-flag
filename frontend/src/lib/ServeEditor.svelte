<script>
  import { TOTAL_WEIGHT, bucketFields, keyField, variationLabel } from './flag.js'

  /** What a rule or the default rule serves: { variation } or { rollout }.
    * part: 'choice' (the radios and the variation), 'rollout' (the percentages, when a rollout) or both.
    * footer: shown at the bottom of the rollout box (the experiment on it). locked: an experiment runs on it, so what it
    * serves stays. */
  let { serve = $bindable(), variations, fields, type, part = 'both', footer = null, locked = false } = $props()
  const lockedTitle = 'An experiment runs on this rule: stop it to change it'

  const key = $derived(keyField(fields))
  const group = `serve-${nextGroup++}` // the radios of this editor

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

  /** A share typed in or slid to: the others make up the difference, the next variations first, then the previous ones,
    * so the shares still add up to 100%. */
  function setWeight(i, percent) {
    const next = [...shares]
    const wanted = Math.min(TOTAL_WEIGHT, Math.max(0, Math.round(Number(percent || 0) * (TOTAL_WEIGHT / 100))))
    let delta = wanted - next[i]
    next[i] = wanted
    const others = [...next.keys()].filter((j) => j > i).concat([...next.keys()].filter((j) => j < i).reverse())
    for (const j of others) {
      if (delta === 0) break
      const take = delta < 0 ? delta : Math.min(next[j], delta)
      next[j] -= take
      delta -= take
    }
    // the share set and those that adjusted
    next.forEach((weight, j) => { if (weight !== shares[j]) flash(j) })
    setShares(next)
  }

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

<script module>
  let nextGroup = 0
</script>

<!-- A percentage rollout between the variations, or one variation (picked in the list) -->
<div class="serve">
  {#if part !== 'rollout'}
  <fieldset class="lockable inline" disabled={locked} title={locked ? lockedTitle : ''}>
  <!-- A rollout needs two variations to split between -->
  <label class="radio" class:disabled={variations.length < 2 && !serve.rollout}
    title={variations.length < 2 ? 'Add a second variation to split between' : ''}>
    <input type="radio" name={group} checked={!!serve.rollout} onchange={toRollout}
      disabled={variations.length < 2 && !serve.rollout} />
    percentage rollout
  </label>
  <label class="radio">
    <input type="radio" name={group} checked={!serve.rollout} onchange={toVariation} />
    {#if serve.rollout}<span class="as-select">one variation</span>{:else}
      <select value={serve.variation ?? 0} onchange={(e) => (serve.variation = Number(e.currentTarget.value))}>
        {#each variations as _, i}<option value={i}>{variationLabel(variations, i, type)}</option>{/each}
      </select>
      <span class="as-select">variation</span>
    {/if}
  </label>
  </fieldset>
  {/if}

  {#if part !== 'choice' && serve.rollout}
    {@const total = weights.reduce((sum, w) => sum + w.weight, 0)}
    <div class="rollout">
      <fieldset class="lockable" disabled={locked} title={locked ? lockedTitle : ''}>
      {#each variations as _, i}
        <div class="weight" class:flash={flashing.includes(i)}>
          <input type="number" min="0" max="100" step="0.001" value={weightOf(i) / (TOTAL_WEIGHT / 100)}
            onchange={(e) => setWeight(i, e.currentTarget.value)} />
          <span class="pct">%</span>
          <span class="variation-name">{variationLabel(variations, i, type)}</span>
          <input type="range" min="0" max="100" step="1" value={weightOf(i) / (TOTAL_WEIGHT / 100)}
            oninput={(e) => setWeight(i, e.currentTarget.value)} title="{variationLabel(variations, i, type)}: {weightOf(i) / (TOTAL_WEIGHT / 100)}%" />
        </div>
      {/each}
      <div class="rollout-total">
        <span class:bad={total !== TOTAL_WEIGHT}>Total {total / 1000}%{total !== TOTAL_WEIGHT ? ' (must be 100%)' : ''}</span>
        <button class="link" onclick={() => (serve.rollout.weights = evenWeights())}>split evenly</button>
      </div>
      </fieldset>
      {#if serve.rollout}
      {@const unitLabel = serve.rollout.bucketBy ?? (key ? `${key.kind}.${key.name}` : 'the key')}
      <div class="rollout-options">
        {#if locked}
          <span class="muted small" title={lockedTitle}>
            by {unitLabel}{#if serve.rollout.seed != null}, seed {serve.rollout.seed}{/if}
          </span>
        {:else}
        <details class="bucketing">
          <summary class="muted small" title={serve.rollout.seed != null ? "The seed of a past experiment: a new one is set by starting one" : ""}>by {unitLabel}{#if serve.rollout.seed != null}, seed {serve.rollout.seed}{/if}</summary>
        <label>
          Bucket by
          <select value={serve.rollout.bucketBy ?? ''} onchange={(e) => setBucketBy(e.currentTarget.value)}>
            <option value="">{key ? `key attribute (${key.kind}.${key.name})` : '— choose a field —'}</option>
            {#each bucketFields(fields) as f}<option value="{f.kind}.{f.name}">{f.kind}.{f.name} · {f.type}</option>{/each}
          </select>
        </label>
        </details>
        {/if}
      </div>
      {/if}
      {#if footer}<div class="rollout-footer">{@render footer()}</div>{/if}
    </div>
  {/if}
</div>
