<script>
  import { getContext } from 'svelte'
  import { api, experimentHash, experimentsHash } from './api.js'
  import { keyField, variationLabel } from './flag.js'
  import { ofRule, shortDate } from './experiments.js'
  import StopExperimentDialog from './StopExperimentDialog.svelte'

  /** The experiments of a rule (its id, or 'fallthrough'; none while the rule is not saved): the running one with
    * its stop, or the start of one on its rollout; a link to all of them. `label`: how the rule is called. */
  let { rule, serve, variations, type, label } = $props()

  // From FlagEditor: { project, env, feature, list, metrics, blocked, reload }
  const ctx = getContext('experiments')

  const mine = $derived(rule ? ofRule(ctx.list, rule) : { running: null, count: 0, stopped: [] })
  const served = $derived((serve.rollout?.weights ?? []).filter((w) => w.weight > 0).map((w) => w.variation))
  const blocked = $derived(
    !rule ? 'Save the rule first' : ctx.blocked ?? (ctx.metrics.length === 0 ? 'No metrics yet: an app publishes them' : null)
  )

  let dialog
  let stopDialog = $state()
  let form = $state({ continue: '', name: '', hypothesis: '', primary: '', secondary: [], control: '0', reshuffle: false })
  let error = $state(null)
  let busy = $state(false)

  function open() {
    form = {
      continue: '',
      name: `${ctx.feature} · ${label}`,
      hypothesis: '',
      primary: ctx.metrics[0]?.metric ?? '',
      secondary: [],
      control: String(serve.rollout?.control ?? served[0] ?? 0),
      reshuffle: false
    }
    error = null
    dialog.showModal()
  }

  async function start() {
    busy = true
    try {
      const metrics = [form.primary, ...form.secondary.filter((m) => m !== form.primary)].filter(Boolean)
      const started = await api.startExperiment(ctx.project, ctx.env, ctx.feature, {
        rule,
        name: form.name,
        hypothesis: form.hypothesis,
        metrics,
        control: Number(form.control),
        reshuffle: form.reshuffle,
        ...(form.continue ? { continue: form.continue } : {})
      })
      dialog.close()
      await ctx.reload()
      location.hash = experimentHash(ctx.project, ctx.env, started.id)
    } catch (e) {
      error = e.message
    } finally {
      busy = false
    }
  }

  const continued = $derived(mine.stopped.find((x) => x.id === form.continue))

  // The unit of the experiment: the kind of the field it buckets by (the key attribute's by default). The metrics
  // that judge it must be measured on that kind, or exposures and metric events never join.
  const key = $derived(keyField(ctx.fields))
  const unit = $derived(serve.rollout?.bucketBy ? serve.rollout.bucketBy.split('.')[0] : key?.kind ?? null)
  const judged = $derived(
    continued ? continued.metrics : [form.primary, ...form.secondary.filter((m) => m !== form.primary)].filter(Boolean)
  )
  const metricOf = (name) => ctx.metrics.find((m) => m.metric === name)
  const misfits = $derived(judged.filter((m) => metricOf(m) && unit && metricOf(m).unitKind !== unit))
  const primaryMisfit = $derived(judged.length > 0 && misfits.includes(judged[0]))

  /** Running a stopped experiment again: reshuffled by default, so units do not carry what they saw last time. */
  function pickExperiment(value) {
    form.continue = value
    form.reshuffle = value !== ''
  }
</script>

<div class="experiment-controls">
  {#if mine.running}
    <span class="badge running">experiment running</span>
    <a href={experimentHash(ctx.project, ctx.env, mine.running.id)}>{mine.running.name}</a>
    <span class="muted small">since {shortDate(mine.running.iterations[mine.running.iterations.length - 1].startedAt)}</span>
    <button class="small" onclick={() => stopDialog.open()} disabled={!!ctx.blocked} title={ctx.blocked ?? ''}>Stop</button>
    <StopExperimentDialog bind:this={stopDialog} project={ctx.project} env={ctx.env} experiment={mine.running} {type}
      onstopped={() => ctx.reload()} />
  {:else if serve.rollout}
    <button class="small" onclick={open} disabled={!!blocked} title={blocked ?? 'Test the variations of this rollout: who converts more'}>
      Start experiment
    </button>
  {/if}
  {#if mine.count > 0}
    <a class="small" href={experimentsHash(ctx.project, ctx.env, { feature: ctx.feature, rule })}>
      {mine.count === 1 ? '1 experiment' : `${mine.count} experiments`} of this rule →
    </a>
  {/if}
</div>

<dialog bind:this={dialog} class="modal">
  <h2>Start an experiment on {label}</h2>
  <p class="muted">Its rollout splits the audience of the rule; every unit counts with the variation it sees first.</p>
  {#if mine.stopped.length > 0}
    <label class="field">
      Experiment
      <select value={form.continue} onchange={(e) => pickExperiment(e.currentTarget.value)}>
        <option value="">A new one</option>
        {#each mine.stopped as x (x.id)}<option value={x.id}>Run "{x.name}" again (iteration {x.iterations.length + 1})</option>{/each}
      </select>
    </label>
  {/if}
  {#if continued}
    <p class="muted small">{continued.hypothesis || 'No hypothesis.'} Judged by {continued.metrics.join(', ') || '—'}.</p>
  {:else}
    <label class="field">Name <input bind:value={form.name} /></label>
    <label class="field">
      Hypothesis
      <textarea rows="2" placeholder="Grid sells more than list" bind:value={form.hypothesis}></textarea>
    </label>
    <label class="field">
      Primary metric
      <select bind:value={form.primary}>
        {#each ctx.metrics as m (m.metric)}<option value={m.metric}>{m.metric} ({m.unitKind}, {m.value})</option>{/each}
      </select>
    </label>
    {#if ctx.metrics.length > 1}
      <fieldset>
        <legend>Secondary metrics</legend>
        {#each ctx.metrics.filter((m) => m.metric !== form.primary) as m (m.metric)}
          <label class="check-label"><input type="checkbox" bind:group={form.secondary} value={m.metric} /> {m.metric}</label>
        {/each}
      </fieldset>
    {/if}
  {/if}
  <label class="field">
    Control
    <select bind:value={form.control} title="The variation the others are compared with: what was served before">
      {#each served as v}<option value={String(v)}>{variationLabel(variations, v, type)}</option>{/each}
    </select>
  </label>
  <p class="field">
    Unit
    <span title="Each value gets one variation. Set by Bucket by in the rollout of the rule">
      <b>{serve.rollout?.bucketBy ?? (key ? `${key.kind}.${key.name}` : 'the key')}</b>
      <span class="muted small">— the rollout's Bucket by</span>
    </span>
  </p>
  {#if misfits.length > 0}
    <div class="alert {primaryMisfit ? 'error' : 'warn'}">
      The experiment splits <b>{unit}</b> units, but {misfits.map((m) => `${m} is measured on ${metricOf(m).unitKind}`).join(', ')}:
      {primaryMisfit ? 'its primary metric would never join. Pick another metric, or change Bucket by in the rollout and save.' : 'those metrics will show no results.'}
    </div>
  {/if}
  <label class="check-label" title="A new random seed: every unit lands in a new bucket">
    <input type="checkbox" bind:checked={form.reshuffle} />
    Reshuffle units
    <span class="muted small">
      {continued ? '— recommended: units would otherwise get what they saw last time' : '— units get new variations, not the ones the rollout gave them so far'}
    </span>
  </label>
  {#if error}<div class="alert error">{error}</div>{/if}
  <div class="modal-actions">
    <button onclick={() => dialog.close()}>Cancel</button>
    <button class="primary" disabled={busy || primaryMisfit || (!continued && (!form.name.trim() || !form.primary))} onclick={start}>Start</button>
  </div>
</dialog>
