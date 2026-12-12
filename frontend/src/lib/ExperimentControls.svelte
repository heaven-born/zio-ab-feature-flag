<script>
  import { getContext } from 'svelte'
  import { experimentHash, experimentsHash } from './api.js'
  import { ofRule, shortDate } from './experiments.js'
  import StopExperimentDialog from './StopExperimentDialog.svelte'
  import StartExperimentDialog from './StartExperimentDialog.svelte'

  /** The experiments of a rule (its id, or 'fallthrough'; none while the rule is not saved): the running one with
    * its stop, or the start of one on its rollout; a link to all of them. `label`: how the rule is called. */
  let { rule, serve, variations, type, label } = $props()

  // From FlagEditor: { project, env, feature, list, metrics, blocked, reload }
  const ctx = getContext('experiments')

  const mine = $derived(rule ? ofRule(ctx.list, rule) : { running: null, count: 0, stopped: [] })
  const blocked = $derived(
    !rule ? 'Save the rule first' : ctx.blocked ?? (ctx.metrics.length === 0 ? 'No metrics yet: an app publishes them' : null)
  )

  let stopDialog = $state()
  let startDialog = $state()

  const lastOf = (x) => x.iterations[x.iterations.length - 1]

  // The latest stopped experiment of the rule: the start dialog offers to run it again
  const lastRun = $derived([...mine.stopped].sort((a, b) => lastOf(b).stoppedAt - lastOf(a).stoppedAt)[0] ?? null)

  async function started(experiment) {
    await ctx.reload()
    location.hash = experimentHash(ctx.project, ctx.env, experiment.id)
  }
</script>

<div class="experiment-controls">
  {#if mine.running}
    <span class="badge running">experiment running</span>
    <a href={experimentHash(ctx.project, ctx.env, mine.running.id)}>{mine.running.name}</a>
    <span class="muted small" title="Who gets what stays as it started: the rule cannot change until the experiment stops">
      since {shortDate(lastOf(mine.running).startedAt)} · the rule is locked while it runs
    </span>
    <button class="small" onclick={() => stopDialog.open()} disabled={!!ctx.blocked} title={ctx.blocked ?? ''}>Stop</button>
    <StopExperimentDialog bind:this={stopDialog} project={ctx.project} env={ctx.env} experiment={mine.running} {type}
      onstopped={() => ctx.reload()} />
  {:else if serve.rollout}
    <button class="small" onclick={() => startDialog.open(lastRun)} disabled={!!blocked}
      title={blocked ?? (lastRun ? `Runs "${lastRun.name}" again, as its next iteration (or start a different one)` : 'Test the variations of this rollout: who converts more')}>
      Start experiment
    </button>
  {/if}
  {#if mine.count > 0 && (serve.rollout || mine.running)}
    <a class="small" href={experimentsHash(ctx.project, ctx.env, { feature: ctx.feature, rule })}>
      {mine.count === 1 ? '1 experiment' : `${mine.count} experiments`} of this rule →
    </a>
  {/if}
</div>

{#if rule}
  <StartExperimentDialog bind:this={startDialog} project={ctx.project} env={ctx.env} feature={ctx.feature} {rule} {label}
    config={ctx.saved} fields={ctx.fields} metrics={ctx.metrics} {type} onstarted={started} last={lastRun} />
{/if}
