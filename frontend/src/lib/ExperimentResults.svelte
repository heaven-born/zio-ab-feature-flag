<script>
  import { api } from './api.js'
  import { variationLabel } from './flag.js'

  /** The results of the experiments of a flag (rollouts marked Experiment), judged by a metric: per variation, the
    * units exposed, the conversion rate or mean value, and the lift against the control (the first variation). */
  let { project, env, name, type, flag } = $props()

  let metrics = $state([])
  let metric = $state('')
  let period = $state('saved') // saved: since the flag was saved; or hours
  let results = $state(null)
  let error = $state(null)
  let loading = $state(false)

  const serves = $derived([...flag.config.rules, flag.config.fallthrough])
  const running = $derived(serves.some((s) => s.rollout?.experiment))
  const metricInfo = $derived(metrics.find((m) => m.metric === metric))

  $effect(() => {
    api.metrics(project, env).then(
      (all) => {
        metrics = all
        if (!metric && all.length > 0) metric = all[0].metric
      },
      (e) => (error = e.message)
    )
  })

  $effect(() => {
    if (metric) load(metric, period)
  })

  async function load(metric, period) {
    loading = true
    try {
      const since = period === 'saved' ? null : period === 'all' ? 0 : Date.now() - Number(period) * 3600_000
      results = await api.results(project, env, name, metric, since)
      error = null
    } catch (e) {
      error = e.message
    } finally {
      loading = false
    }
  }

  const pct = (x, digits = 1) => (x == null ? '—' : `${(x * 100).toFixed(digits)}%`)
  const signed = (x) => (x == null ? '—' : `${x > 0 ? '+' : ''}${(x * 100).toFixed(1)}%`)
  const num = (x) => (Math.abs(x) >= 100 ? x.toFixed(0) : x.toFixed(2))

  /** A sample ratio mismatch: a share far from what the rollout gives (|z| > 3.3, p < 0.001): the split is broken
    * (lost exposures, a bug in who gets evaluated), so the results cannot be trusted. */
  function mismatch(experiment) {
    const n = experiment.units
    return n > 0 && experiment.variations.some((v) => {
      const e = v.expectedShare
      return e != null && e > 0 && e < 1 && Math.abs(v.share - e) / Math.sqrt((e * (1 - e)) / n) > 3.3
    })
  }

  function verdict(v) {
    if (v.control || v.pValue == null) return ''
    if (v.pValue >= 0.05) return 'flat'
    return v.lift > 0 ? 'win' : 'loss'
  }
</script>

<section class="card results">
  <div class="results-head">
    <h2>Experiment results</h2>
    {#if metrics.length > 0}
      <label>
        Metric
        <select bind:value={metric}>
          {#each metrics as m (m.metric)}
            <option value={m.metric}>{m.metric} ({m.unitKind}, {m.value})</option>
          {/each}
        </select>
      </label>
      <label>
        From
        <select bind:value={period}>
          <option value="saved">the flag's last save</option>
          <option value="24">the last 24 hours</option>
          <option value="168">the last 7 days</option>
          <option value="all">the beginning</option>
        </select>
      </label>
      {#if loading}<span class="muted small">loading…</span>{/if}
    {/if}
  </div>
  <p class="muted">
    {#if running}
      Units (by their key) count once, with the variation they saw first; their metric events after that are compared
      against the control, the first variation.
    {:else}
      No rollout of this flag is marked as an experiment: mark one (Experiment, under its percentage rollout) to
      collect results.
    {/if}
  </p>

  {#if error}
    <div class="alert error">{error}</div>
  {:else if metrics.length === 0}
    <div class="alert">No metrics yet: the SDK publishes them when an app with a metric family starts.</div>
  {:else if results}
    {#if results.experiments.length === 0}
      <p class="muted small">No exposures since {new Date(results.since).toLocaleString()}.</p>
    {/if}
    {#each results.experiments as x (x.rule + x.unitKind)}
      <h3>
        {#if x.rule === 'fallthrough'}Default rule
        {:else if x.ruleIndex != null}Rule {x.ruleIndex + 1} <code class="small">{x.condition}</code>
        {:else}<span title="Rule id {x.rule}">Deleted rule</span>{/if}
        <span class="muted small">· {x.units.toLocaleString()} {x.unitKind} units</span>
        {#if x.mixed > 0}<span class="muted small" title="Units that saw several variations (the rollout changed under them): left out">· {x.mixed} mixed, left out</span>{/if}
      </h3>
      {#if !x.sameUnit}
        <div class="alert">
          The experiment splits <b>{x.unitKind}</b> units, but {results.metric.metric} is measured on
          <b>{results.metric.unitKind}</b>: nothing joins. Pick a metric of {x.unitKind}.
        </div>
      {:else}
        {#if mismatch(x)}
          <div class="alert error">
            Sample ratio mismatch: the variations got shares far from the rollout's. Exposures are lost or the split
            is biased; do not trust these results.
          </div>
        {/if}
        <table class="results-table">
          <thead>
            <tr>
              <th>Variation</th><th>Units</th><th>Share (rollout)</th>
              <th>{metricInfo?.value === 'conversion' ? 'Conversion' : 'Mean per unit'}</th>
              <th>Lift (95% interval)</th><th>p-value</th>
            </tr>
          </thead>
          <tbody>
            {#each x.variations as v (v.variation)}
              <tr class={verdict(v)}>
                <td>
                  {variationLabel(flag.config.variations, v.variation, type)}
                  {#if v.control}<span class="badge">control</span>{/if}
                </td>
                <td>{v.units.toLocaleString()}</td>
                <td>{pct(v.share)} <span class="muted">({pct(v.expectedShare, 0)})</span></td>
                <td>
                  {#if metricInfo?.value === 'conversion'}
                    {pct(v.mean, 2)} <span class="muted small">{v.converted.toLocaleString()} converted</span>
                  {:else}
                    {num(v.mean)}
                  {/if}
                </td>
                <td>
                  {#if v.control}<span class="muted">—</span>{:else}
                    <b>{signed(v.lift)}</b>
                    {#if v.liftLow != null}<span class="muted small">[{signed(v.liftLow)}, {signed(v.liftHigh)}]</span>{/if}
                  {/if}
                </td>
                <td>
                  {#if v.pValue != null}
                    {v.pValue < 0.001 ? '< 0.001' : v.pValue.toFixed(3)}
                    {#if verdict(v) === 'win'}<span class="badge win">better</span>{:else if verdict(v) === 'loss'}<span class="badge loss">worse</span>{/if}
                  {:else}<span class="muted">—</span>{/if}
                </td>
              </tr>
            {/each}
          </tbody>
        </table>
      {/if}
    {/each}
    {#if results.experiments.length > 0}
      <p class="muted small">From {new Date(results.since).toLocaleString()}. Significant at p &lt; 0.05 (a z-test, not corrected for peeking).</p>
    {/if}
  {/if}
</section>
