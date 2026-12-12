<script>
  import { api } from './api.js'

  /** The metrics SDKs published (Metric enums in the code): what experiments can be judged by. */
  let { project, env } = $props()

  let metrics = $state(null)
  let error = $state(null)

  $effect(() => {
    load()
  })

  async function load() {
    try {
      metrics = await api.metrics(project, env)
      error = null
    } catch (e) {
      error = e.message
    }
  }

  async function setBetter(m, better) {
    try {
      const saved = await api.setMetricBetter(project, env, m.metric, better)
      m.better = saved.better
    } catch (e) {
      error = e.message
    }
  }

  const kinds = { conversion: 'conversion', int: 'count (int)', double: 'value (double)' }
</script>

{#if error}
  <div class="alert error">{error}</div>
{:else if metrics === null}
  <p class="muted">Loading…</p>
{:else}
  <p class="muted">
    Metrics are declared in the code (an enum of <code>Metric</code>s) and published by the SDK when it starts; the
    app sends their events with <code>metrics.track</code>. A feature's experiment results compare them by variation,
    joined by unit: a metric of customers judges experiments that split customers. <b>Better</b> says which way a
    metric improves, set here: an experiment that moves a secondary metric the other way gets a guardrail warning.
  </p>
  {#if metrics.length === 0}
    <div class="alert">No metrics yet: start an app whose SDK has a metric family.</div>
  {:else}
    <table>
      <thead><tr><th>Metric</th><th>Unit</th><th>Value</th><th title="Which way the metric improves: an experiment that moves it the other way gets a guardrail warning">Better</th><th>Events, 7 days</th><th>Published</th></tr></thead>
      <tbody>
        {#each metrics as m (m.metric)}
          <tr>
            <td class="mono">{m.metric}</td>
            <td class="muted">{m.unitKind}</td>
            <td><span class="tag">{kinds[m.value] ?? m.value}</span></td>
            <td>
              <select value={m.better} onchange={(e) => setBetter(m, e.currentTarget.value)}>
                <option value="higher">↑ higher</option>
                <option value="lower">↓ lower</option>
              </select>
            </td>
            <td>{m.events7d == null ? '—' : m.events7d.toLocaleString()}</td>
            <td class="muted small">{new Date(m.publishedAt).toLocaleString()}</td>
          </tr>
        {/each}
      </tbody>
    </table>
    {#if metrics.some((m) => m.events7d == null)}
      <p class="muted small">Event counts are unavailable: ClickHouse does not answer.</p>
    {/if}
  {/if}
{/if}
