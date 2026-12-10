<script>
  import { TOTAL_WEIGHT, bucketFields, keyField, variationLabel } from './flag.js'

  /** What a rule or the default rule serves: { variation } or { rollout }. */
  let { serve = $bindable(), variations, fields, rolloutOnly = false } = $props()

  const choice = $derived(serve.rollout ? 'rollout' : String(serve.variation ?? 0))
  const key = $derived(keyField(fields))

  function evenWeights() {
    const n = variations.length
    const base = Math.floor(TOTAL_WEIGHT / n)
    return variations.map((_, i) => ({ variation: i, weight: base + (i === 0 ? TOTAL_WEIGHT - base * n : 0) }))
  }

  function choose(value) {
    if (value === 'rollout') {
      serve.rollout = { weights: evenWeights(), experiment: false }
      delete serve.variation
    } else {
      serve.variation = Number(value)
      delete serve.rollout
    }
  }

  // One variation served is a split of 100% to it
  const weights = $derived(
    serve.rollout ? serve.rollout.weights : [{ variation: serve.variation ?? 0, weight: TOTAL_WEIGHT }]
  )
  const weightOf = (i) => weights.find((w) => w.variation === i)?.weight ?? 0

  /** Rollout-only: the first change of a percentage turns the variation served into a rollout, an experiment. */
  function ensureRollout() {
    if (serve.rollout) return
    serve.rollout = { weights: variations.map((_, i) => ({ variation: i, weight: weightOf(i) })), experiment: true }
    delete serve.variation
  }

  function setWeight(i, percent) {
    ensureRollout()
    const weight = Math.max(0, Math.round(Number(percent || 0) * 1000))
    const weights = serve.rollout.weights.filter((w) => w.variation !== i)
    weights.push({ variation: i, weight })
    serve.rollout.weights = weights.sort((a, b) => a.variation - b.variation)
  }

  function setBucketBy(value) {
    if (value) serve.rollout.bucketBy = value
    else delete serve.rollout.bucketBy
  }

  function setSeed(text) {
    if (text === '') delete serve.rollout.seed
    else serve.rollout.seed = parseInt(text, 10)
  }
</script>

<div class="serve">
  {#if !rolloutOnly}
    <select value={choice} onchange={(e) => choose(e.currentTarget.value)}>
      {#each variations as _, i}<option value={String(i)}>{variationLabel(variations, i)}</option>{/each}
      <option value="rollout">Percentage rollout…</option>
    </select>
  {/if}

  {#if serve.rollout || rolloutOnly}
    {@const total = weights.reduce((sum, w) => sum + w.weight, 0)}
    <div class="rollout">
      {#each variations as _, i}
        <div class="weight">
          <input type="number" min="0" max="100" step="0.001" value={weightOf(i) / 1000}
            oninput={(e) => setWeight(i, e.currentTarget.value)} />
          <span class="pct">%</span>
          <span class="variation-name">{variationLabel(variations, i)}</span>
          <div class="bar"><div style="width: {Math.min(100, weightOf(i) / 1000)}%"></div></div>
        </div>
      {/each}
      <div class="rollout-total">
        <span class:bad={total !== TOTAL_WEIGHT}>Total {total / 1000}%{total !== TOTAL_WEIGHT ? ' (must be 100%)' : ''}</span>
        <button class="link" onclick={() => { ensureRollout(); serve.rollout.weights = evenWeights() }}>split evenly</button>
      </div>
      {#if serve.rollout}
      <div class="rollout-options">
        <label>
          Bucket by
          <select value={serve.rollout.bucketBy ?? ''} onchange={(e) => setBucketBy(e.currentTarget.value)}>
            <option value="">{key ? `key attribute (${key.kind}.${key.name})` : '— choose a field —'}</option>
            {#each bucketFields(fields) as f}<option value="{f.kind}.{f.name}">{f.kind}.{f.name} · {f.type}</option>{/each}
          </select>
        </label>
        <label title="Set a new seed to reshuffle who gets what, e.g. to restart an experiment">
          Seed
          <input type="number" step="1" placeholder="none" value={serve.rollout.seed ?? ''} oninput={(e) => setSeed(e.currentTarget.value)} />
        </label>
        <label class="check-label" title="Evaluations report inExperiment, for the experiment's analytics">
          <input type="checkbox" bind:checked={serve.rollout.experiment} />
          Experiment
        </label>
      </div>
      {/if}
    </div>
  {/if}
</div>
