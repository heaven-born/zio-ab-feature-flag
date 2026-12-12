<script>
  import ClickHint from './ClickHint.svelte'
  import { isGlobal, silentIn } from './metricScope.js'

  /** What counts of a metric in an experiment of `project` in `env`, in one short line: a global metric's sources
    * behind a small "source projects" hint (a click lists them), not spelled out. */
  let { metric, project, env } = $props()

  const sources = $derived(metric?.sources ?? [])
  const silent = $derived(silentIn(metric, env))
</script>

{#if metric}
  <p class="muted small scope-note">
    {#if isGlobal(metric)}
      {#if sources.length === 0}
        Global metric with no sources yet: no events count.
      {:else}
        Global metric: counted from the events of its <ClickHint label="source projects">
          <span><b>Sources:</b> {sources.join(', ')}</span>
          <span class="muted">Edited in Organization → Global metrics.</span>
        </ClickHint>.
        {#if silent}None of them publishes it in {env} yet: no events will count.{/if}
      {/if}
    {:else}
      Local to {project}: counted from {project}'s events only.
      {#if silent}{project} does not publish it in {env}: no events will count.{/if}
    {/if}
  </p>
{/if}
