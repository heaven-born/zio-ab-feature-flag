<script>
  import { api, experimentsHash, featureHash } from './api.js'
  import { variationColors, variationLabel } from './flag.js'
  import VariationTag from './VariationTag.svelte'
  import { setContext } from 'svelte'
  import { changeText, date, defaultAudience, differences, ruleLabel, snapshotOf } from './experiments.js'
  import StartExperimentDialog from './StartExperimentDialog.svelte'
  import ResultsTable from './ResultsTable.svelte'
  import StopExperimentDialog from './StopExperimentDialog.svelte'

  /** An experiment: what it tests, its iterations (each with what it tested then) and the results of one, by a metric. */
  let { project, env, id, changes, from = {} } = $props() // from: the list's filters, for the back link

  let experiment = $state(null)
  let metrics = $state([])
  let type = $state(null)
  let error = $state(null)
  let iteration = $state(null) // its number; the last by default
  let metric = $state('') // the primary one by default
  let results = $state(null)
  let resultsError = $state(null)
  let editing = $state(null) // the edit form, in a dialog
  let editDialog = $state()
  let editError = $state(null)
  let stopDialog = $state()
  let startDialog = $state()
  let view = $state(null) // the experiment's feature, with its saved flag
  let siblings = $state([]) // the experiments of the feature

  $effect(() => {
    changes
    load()
  })

  async function load() {
    try {
      const [x, all] = await Promise.all([api.experiment(project, env, id), api.metrics(project, env)])
      experiment = x
      metrics = all
      error = null
      if (iteration == null || !x.iterations.some((i) => i.number === iteration)) iteration = x.iterations[x.iterations.length - 1].number
      if (!metric) metric = x.metrics[0] ?? all[0]?.metric ?? ''
      api.feature(project, env, x.feature).then((f) => {
        view = f
        type = f.description.variation.type
      }, () => {})
      api.experiments(project, env, x.feature).then((list) => (siblings = list), () => {})
    } catch (e) {
      error = e.message
    }
  }

  $effect(() => {
    if (experiment && iteration != null && metric) loadResults(iteration, metric, changes)
  })

  // Guardrails: the secondary metrics, read for each iteration shown: a variation that moves one the wrong way
  let guardrails = $state([])
  $effect(() => {
    if (experiment && iteration != null) loadGuardrails(iteration, experiment.metrics.slice(1), changes)
  })

  async function loadGuardrails(iteration, secondary) {
    const all = await Promise.all(
      secondary.map((m) => api.experimentResults(project, env, id, iteration, m).catch(() => null))
    )
    guardrails = all.filter(Boolean).flatMap(guardrailWarnings)
  }

  /** The variations of a secondary metric's results that move it the wrong way: worse (p < 0.05), or probably worse
    * (p < 0.1: a guardrail does not wait for proof). */
  function guardrailWarnings(results) {
    const lower = results.better === 'lower'
    return results.results.filter((g) => g.sameUnit).flatMap((g) => {
      const control = g.variations.find((v) => v.control)
      return g.variations
        .filter((v) => !v.control && v.pValue != null && v.lift != null && v.pValue < 0.1 && (v.lift > 0) === lower)
        .map((v) => ({ metric: results.metric.metric, variation: v.variation, control: control?.variation, lift: v.lift,
          pValue: v.pValue, sure: v.pValue < 0.05, lower }))
    })
  }

  async function loadResults(iteration, metric) {
    try {
      results = await api.experimentResults(project, env, id, iteration, metric)
      resultsError = null
    } catch (e) {
      resultsError = e.message
    }
  }

  const run = $derived(experiment?.iterations.find((i) => i.number === iteration))
  const snapshot = $derived(run?.snapshot)
  const last = $derived(experiment?.iterations[experiment.iterations.length - 1])

  // The colors of the variations shown: as the flag has them now, for the variations it still has at their index
  const colors = $derived.by(() => {
    const shown = snapshot ?? last?.snapshot
    if (!shown) return []
    const flag = view?.flag?.config
    const same = (i) => flag && JSON.stringify(flag.variations[i]) === JSON.stringify(shown.variations[i])
    return variationColors({ variations: shown.variations, colors: shown.variations.map((_, i) => (same(i) ? flag.colors?.[i] ?? '' : '')) })
  })
  setContext('colors', { of: (i) => colors[i] })

  // Running it again: on its rule as it is saved now, when the rule still serves a rollout and runs no other experiment
  const now = $derived(experiment && view ? snapshotOf(view.flag?.config, experiment.rule) : null)
  const busyRule = $derived(experiment ? siblings.find((x) => x.rule === experiment.rule && x.status === 'running') : null)
  const cannotRun = $derived(
    !now ? 'Its rule is gone or serves no percentage rollout now' : busyRule ? `"${busyRule.name}" runs on its rule` : null
  )

  // How an iteration differs from the one before it
  const changesOf = (i) => {
    const before = experiment.iterations.find((x) => x.number === i.number - 1)
    return before ? differences(before.snapshot, i.snapshot, type, `the key (${i.snapshot.unitKind})`) : []
  }
  const changed = $derived(run ? changesOf(run) : [])

  function edit() {
    editing = {
      name: experiment.name,
      hypothesis: experiment.hypothesis,
      primary: experiment.metrics[0] ?? metrics[0]?.metric ?? '',
      secondary: experiment.metrics.slice(1),
      control: String(last.snapshot.control)
    }
    editError = null
    editDialog.showModal()
  }

  async function saveEdit() {
    try {
      const metricsList = [editing.primary, ...editing.secondary.filter((m) => m !== editing.primary)].filter(Boolean)
      experiment = await api.editExperiment(project, env, id, {
        name: editing.name,
        hypothesis: editing.hypothesis,
        metrics: metricsList,
        ...(experiment.status === 'running' ? { control: Number(editing.control) } : {})
      })
      editDialog.close()
    } catch (e) {
      editError = e.message
    }
  }
</script>

<a href={from.in === 'feature' && from.feature ? featureHash(project, env, from.feature, from.rule ?? null, 'experiments') : experimentsHash(project, env, from)}>
  ← {from.in === 'feature' && from.feature ? `${from.feature} experiments` : 'Experiments'}
</a>

{#if error}<div class="alert error">{error}</div>{/if}

{#if experiment}
  <div class="page-head">
    <h1>{experiment.name} <span class="badge {experiment.status}">{experiment.status}</span></h1>
    <div class="spacer"></div>
    <button onclick={edit}>Edit</button>
    {#if experiment.status !== 'running' && view}
      <button onclick={() => startDialog.open(experiment)} disabled={!!cannotRun}
        title={cannotRun ?? `Run it again, as iteration ${last.number + 1}`}>Run again</button>
      <StartExperimentDialog bind:this={startDialog} {project} {env} feature={experiment.feature} rule={experiment.rule}
        label={now ? ruleLabel(now) : ruleLabel(last.snapshot)} config={view.flag?.config} fields={view.description.fields}
        {metrics} {type} onstarted={(x) => { experiment = x; iteration = x.iterations[x.iterations.length - 1].number }} />
    {/if}
    {#if experiment.status === 'running'}
      <button class="danger" onclick={() => stopDialog.open()}>Stop</button>
      <StopExperimentDialog bind:this={stopDialog} {project} {env} {experiment} {type} onstopped={(x) => (experiment = x)} />
    {/if}
  </div>

  <dialog bind:this={editDialog} class="modal" onclose={() => (editing = null)}>
  {#if editing}
      <h2>Edit "{experiment.name}"</h2>
      {#if editError}<div class="alert error">{editError}</div>{/if}
      <label class="field">Name <input bind:value={editing.name} /></label>
      <label class="field">Hypothesis <textarea rows="2" bind:value={editing.hypothesis}></textarea></label>
      <label class="field">
        Primary metric
        <select bind:value={editing.primary}>
          {#each metrics as m (m.metric)}<option value={m.metric}>{m.metric} ({m.unitKind}, {m.value})</option>{/each}
        </select>
      </label>
      {#if metrics.length > 1}
        <div class="field">
          Secondary metrics
          {#each metrics.filter((m) => m.metric !== editing.primary) as m (m.metric)}
            <label class="check-label"><input type="checkbox" bind:group={editing.secondary} value={m.metric} /> {m.metric}</label>
          {/each}
        </div>
      {/if}
      {#if experiment.status === 'running'}
        <label class="field">
          Control
          <select bind:value={editing.control} title="The variation the others are compared with; who gets what stays">
            {#each last.snapshot.weights.filter((w) => w.weight > 0) as w (w.variation)}
              <option value={String(w.variation)}>{variationLabel(last.snapshot.variations, w.variation, type)}</option>
            {/each}
          </select>
        </label>
      {/if}
      <div class="modal-actions">
        <button onclick={() => editDialog.close()}>Cancel</button>
        <button class="primary" disabled={!editing.name.trim()} onclick={saveEdit}>Save</button>
      </div>
  {/if}
  </dialog>

  <dl class="experiment-meta">
    <dt>Hypothesis</dt><dd>{experiment.hypothesis || '—'}</dd>
    <dt>Feature</dt><dd><a href={featureHash(project, env, experiment.feature)}>{experiment.feature}</a></dd>
    <dt>Metrics</dt><dd>{experiment.metrics.length ? `${experiment.metrics[0]} (primary)${experiment.metrics.slice(1).map((m) => `, ${m}`).join('')}` : '—'}</dd>
    {#if experiment.winner != null}
      <dt>Winner</dt><dd><b><VariationTag variations={last.snapshot.variations} index={experiment.winner} {type} /></b></dd>
    {/if}
  </dl>

  <section class="card">
    <div class="results-head">
      <h2>Rule</h2>
      <select bind:value={iteration} aria-label="Iteration">
        {#each [...experiment.iterations].reverse() as i (i.number)}
          {@const diff = changesOf(i)}
          <option value={i.number}>
            #{i.number} · {date(i.startedAt)}{i.stoppedAt ? ` – ${date(i.stoppedAt)}` : ' – running'}{diff.length ? ` · ${diff.map((d) => d.what).join(', ')}` : ''}
          </option>
        {/each}
      </select>
    </div>
    {#if snapshot}
      <dl class="experiment-meta">
        <dt>Rule</dt>
        <dd>
          <a href={featureHash(project, env, experiment.feature, experiment.rule)} title="This rule in the flag">{ruleLabel(snapshot)}</a>
          {#if snapshot.condition}<code class="small">{snapshot.condition}</code>
          {:else if defaultAudience(snapshot)}<span class="muted small">— {defaultAudience(snapshot)}</span>{/if}
          {#if run.stopReason === 'the rule was deleted'}<span class="muted small">(deleted)</span>{/if}
        </dd>
        <dt>Split</dt><dd>{#each snapshot.weights.filter((w) => w.weight > 0) as w, k}{k > 0 ? ' / ' : ''}<VariationTag variations={snapshot.variations} index={w.variation} {type} /> {w.weight / 1000}%{/each}</dd>
        <dt>Control</dt><dd><VariationTag variations={snapshot.variations} index={snapshot.control} {type} /></dd>
        <dt>Unit</dt><dd>{snapshot.bucketBy ?? `the key (${snapshot.unitKind})`}{#if snapshot.seed != null} <span class="muted small">· seed {snapshot.seed}</span>{/if}</dd>
        {#if run.number > 1}
          <dt>Changes</dt>
          <dd>
            {#if changed.length === 0}
              <span class="muted">Same as iteration {run.number - 1}</span>
            {:else}
              Since iteration {run.number - 1}:
              {#each changed as d, i}{i > 0 ? '; ' : ' '}<span class:changed={d.assigns}>{changeText(d)}</span>{/each}
            {/if}
          </dd>
        {/if}
        {#if run.stoppedAt}
          <dt>Stopped</dt><dd>{date(run.stoppedAt)}{run.stopReason !== 'stopped' ? ` · ${run.stopReason}` : ''}</dd>
        {/if}
      </dl>
    {/if}
  </section>

  <section class="card results">
    <div class="results-head">
      <h2>Results</h2>
      <label>
        Metric
        <select bind:value={metric}>
          {#each metrics as m (m.metric)}
            <option value={m.metric}>{m.metric}{experiment.metrics[0] === m.metric ? ' (primary)' : ''}</option>
          {/each}
        </select>
      </label>
    </div>
    {#each guardrails as g}
      <div class="alert warn small">
        ⚠ <b>{g.metric}</b> {g.sure ? 'is worse' : 'is probably worse'} with
        <VariationTag variations={snapshot?.variations ?? []} index={g.variation} {type} /> than with
        <VariationTag variations={snapshot?.variations ?? []} index={g.control} {type} />:
        {g.lift > 0 ? '+' : ''}{(g.lift * 100).toFixed(1)}% (p {g.pValue < 0.001 ? '< 0.001' : `= ${g.pValue.toFixed(3)}`}){g.lower ? ', and lower is better' : ''}.
        A secondary metric guards against harm: check it before rolling the variation out.
        {#if metric !== g.metric}<button class="link small" onclick={() => (metric = g.metric)}>Show it</button>{/if}
      </div>
    {/each}
    {#if resultsError}<div class="alert error">{resultsError}</div>
    {:else if results && snapshot}<ResultsTable {results} variations={snapshot.variations} {type} />{/if}
  </section>
{/if}
