<script>
  import { api, experimentsHash, featureHash } from './api.js'
  import { variationLabel } from './flag.js'
  import { date, ruleLabel, splitLabel } from './experiments.js'
  import ResultsTable from './ResultsTable.svelte'
  import StopExperimentDialog from './StopExperimentDialog.svelte'

  /** An experiment: what it tests, its iterations (each with what it tested then) and the results of one, by a metric. */
  let { project, env, id, changes } = $props()

  let experiment = $state(null)
  let metrics = $state([])
  let type = $state(null)
  let error = $state(null)
  let iteration = $state(null) // its number; the last by default
  let metric = $state('') // the primary one by default
  let results = $state(null)
  let resultsError = $state(null)
  let editing = $state(null)
  let stopDialog = $state()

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
      api.feature(project, env, x.feature).then((f) => (type = f.description.variation.type), () => {})
    } catch (e) {
      error = e.message
    }
  }

  $effect(() => {
    if (experiment && iteration != null && metric) loadResults(iteration, metric, changes)
  })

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

  function edit() {
    editing = {
      name: experiment.name,
      hypothesis: experiment.hypothesis,
      primary: experiment.metrics[0] ?? metrics[0]?.metric ?? '',
      secondary: experiment.metrics.slice(1)
    }
  }

  async function saveEdit() {
    try {
      const metricsList = [editing.primary, ...editing.secondary.filter((m) => m !== editing.primary)].filter(Boolean)
      experiment = await api.editExperiment(project, env, id, { name: editing.name, hypothesis: editing.hypothesis, metrics: metricsList })
      editing = null
    } catch (e) {
      error = e.message
    }
  }
</script>

<a href={experimentsHash(project, env)}>← Experiments</a>

{#if error}<div class="alert error">{error}</div>{/if}

{#if experiment}
  <div class="page-head">
    <h1>{experiment.name} <span class="badge {experiment.status}">{experiment.status}</span></h1>
    <div class="spacer"></div>
    {#if !editing}<button onclick={edit}>Edit</button>{/if}
    {#if experiment.status === 'running'}
      <button class="danger" onclick={() => stopDialog.open()}>Stop</button>
      <StopExperimentDialog bind:this={stopDialog} {project} {env} {experiment} {type} onstopped={(x) => (experiment = x)} />
    {/if}
  </div>

  {#if editing}
    <section class="card">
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
      <div class="row">
        <button class="primary" disabled={!editing.name.trim()} onclick={saveEdit}>Save</button>
        <button onclick={() => (editing = null)}>Cancel</button>
      </div>
    </section>
  {/if}

  <dl class="experiment-meta">
    <dt>Hypothesis</dt><dd>{experiment.hypothesis || '—'}</dd>
    <dt>Feature</dt><dd><a href={featureHash(project, env, experiment.feature)}>{experiment.feature}</a></dd>
    <dt>Rule</dt>
    <dd>
      {ruleLabel(last.snapshot)}
      {#if last.snapshot.condition}<code class="small">{last.snapshot.condition}</code>{/if}
      {#if experiment.status !== 'running' && last.stopReason === 'the rule was deleted'}<span class="muted small">(deleted)</span>{/if}
    </dd>
    <dt>Metrics</dt><dd>{experiment.metrics.length ? `${experiment.metrics[0]} (primary)${experiment.metrics.slice(1).map((m) => `, ${m}`).join('')}` : '—'}</dd>
    {#if experiment.winner != null}
      <dt>Winner</dt><dd><b>{variationLabel(last.snapshot.variations, experiment.winner, type)}</b></dd>
    {/if}
  </dl>

  <section class="card results">
    <div class="results-head">
      <h2>Results</h2>
      <label>
        Iteration
        <select bind:value={iteration}>
          {#each [...experiment.iterations].reverse() as i (i.number)}
            <option value={i.number}>#{i.number} · {date(i.startedAt)}{i.stoppedAt ? ` – ${date(i.stoppedAt)}` : ' – running'}</option>
          {/each}
        </select>
      </label>
      <label>
        Metric
        <select bind:value={metric}>
          {#each metrics as m (m.metric)}
            <option value={m.metric}>{m.metric}{experiment.metrics[0] === m.metric ? ' (primary)' : ''}</option>
          {/each}
        </select>
      </label>
    </div>
    {#if snapshot}
      <p class="muted">
        {ruleLabel(snapshot)}{#if snapshot.condition} (<code>{snapshot.condition}</code>){/if}:
        {splitLabel(snapshot, type)}, control <b>{variationLabel(snapshot.variations, snapshot.control, type)}</b>,
        by {snapshot.bucketBy ?? `the key (${snapshot.unitKind})`}{#if snapshot.seed != null}, seed {snapshot.seed}{/if}.
        {#if run.stoppedAt}{run.stopReason === 'stopped' ? 'Stopped.' : `Stopped: ${run.stopReason}.`}{/if}
      </p>
    {/if}
    {#if resultsError}<div class="alert error">{resultsError}</div>
    {:else if results && snapshot}<ResultsTable {results} variations={snapshot.variations} {type} />{/if}
  </section>
{/if}
