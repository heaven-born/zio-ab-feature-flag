<script>
  import VariationTag from './VariationTag.svelte'
  import ScopeNote from './ScopeNote.svelte'

  /** The results of an iteration of an experiment (IterationResults): per unit kind, each variation against the
    * control. `variations`: the variation values the iteration tested.
    * `project`, `env`: of the experiment, to say which events of the metric count. */
  let { results, variations, type, project = null, env = null } = $props()

  const conversion = $derived(results.metric.value === 'conversion')

  const pct = (x, digits = 1) => (x == null ? '—' : `${(x * 100).toFixed(digits)}%`)
  const signed = (x) => (x == null ? '—' : `${x > 0 ? '+' : ''}${(x * 100).toFixed(1)}%`)
  const num = (x) => (Math.abs(x) >= 100 ? x.toFixed(0) : x.toFixed(2))

  /** A sample ratio mismatch: a share far from what the rollout gives (|z| > 3.3, p < 0.001): the split is broken
    * (lost exposures, a bug in who gets evaluated), so the results cannot be trusted. */
  function mismatch(group) {
    const n = group.units
    return n > 0 && group.variations.some((v) => {
      const e = v.expectedShare
      return e != null && e > 0 && e < 1 && Math.abs(v.share - e) / Math.sqrt((e * (1 - e)) / n) > 3.3
    })
  }

  // Better or worse as the metric goes: up, or down for one that should fall (returns, errors)
  const lower = $derived(results.better === 'lower')
  function verdict(v) {
    if (v.control || v.pValue == null) return ''
    if (v.pValue >= 0.05) return 'flat'
    return (v.lift > 0) !== lower ? 'win' : 'loss'
  }
</script>

{#if project && env}
  <ScopeNote metric={{ ...results.metric, scope: results.scope, sources: results.projects }} {project} {env} />
{/if}
{#each results.results as group (group.unitKind)}
  <p class="muted small">
    {group.units.toLocaleString()} {group.unitKind} units
    {#if group.mixed > 0}<span title="Units that saw several variations of the rule (a key shared by several people...): each counts with the one it saw first"> · {group.mixed} saw several variations</span>{/if}
  </p>
  {#if !group.sameUnit}
    <div class="alert">
      The experiment splits <b>{group.unitKind}</b> units, but {results.metric.metric} is measured on
      <b>{results.metric.unitKind}</b>: nothing joins. Pick a metric of {group.unitKind}.
    </div>
  {:else if group.units === 0}
    <p class="muted">No exposures yet.</p>
  {:else}
    {#if mismatch(group)}
      <div class="alert error">
        Sample ratio mismatch: the variations got shares far from the rollout's. Exposures are lost or the split is
        biased; do not trust these results.
      </div>
    {/if}
    <table class="results-table">
      <thead>
        <tr>
          <th>Variation</th><th>Units</th><th>Share (rollout)</th>
          <th>{conversion ? 'Conversion' : 'Mean per unit'}</th>
          <th>Lift (95% interval)</th><th>p-value</th>
        </tr>
      </thead>
      <tbody>
        {#each group.variations as v (v.variation)}
          <tr class={verdict(v)}>
            <td>
              <VariationTag {variations} index={v.variation} {type} />
              {#if v.control}<span class="badge">control</span>{/if}
            </td>
            <td>{v.units.toLocaleString()}</td>
            <td>{pct(v.share)} <span class="muted">({pct(v.expectedShare, 0)})</span></td>
            <td>
              {#if conversion}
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
    <p class="muted small">
      Significant at p &lt; 0.05 (a z-test, not corrected for peeking).{#if lower}{' '}Lower is better for {results.metric.metric}.{/if}
    </p>
  {/if}
{/each}
