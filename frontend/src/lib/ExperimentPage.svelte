<script>
  import JsonEye from './JsonEye.svelte'
  import { api, experimentsHash, featureHash } from './api.js'
  import { variationColors, variationLabel, formatValue } from './flag.js'
  import VariationTag from './VariationTag.svelte'
  import { setContext } from 'svelte'
  import { changeText, date, defaultAudience, differences, ruleLabel, shortDate, snapshotOf } from './experiments.js'
  import StartExperimentDialog from './StartExperimentDialog.svelte'
  import ResultsTable from './ResultsTable.svelte'
  import { isGlobal, metricLabel } from './metricScope.js'
  import ScopeNote from './ScopeNote.svelte'
  import MetricName from './MetricName.svelte'
  import MetricPicker from './MetricPicker.svelte'
  import SearchSelect from './SearchSelect.svelte'
  import SampleSize from './SampleSize.svelte'
  import StopExperimentDialog from './StopExperimentDialog.svelte'

  /** An experiment: what it tests, its iterations (each with what it tested then) and the results of one, by a metric. */
  let { project, env, id, changes, from = {} } = $props() // from: the list's filters, for the back link

  let experiment = $state(null)
  let metrics = $state([])
  let type = $state(null)
  let error = $state(null)
  let iteration = $state(null) // its number; the last by default
  let metricResults = $state({}) // the experiment's metrics: their results for the iteration shown, by name
  let extra = $state('') // another metric of the project, looked at on demand
  let extraResults = $state(null)
  let openMetrics = $state({}) // the secondary metrics unfolded to their full table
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
      api.feature(project, env, x.feature).then((f) => {
        view = f
        type = f.description.variation.type
      }, () => {})
      api.experiments(project, env, x.feature).then((list) => (siblings = list), () => {})
    } catch (e) {
      error = e.message
    }
  }

  // The results of all the experiment's metrics for the iteration shown (an error is kept per metric)
  $effect(() => {
    if (experiment && iteration != null) loadAll(iteration, experiment.metrics, changes)
  })
  async function loadAll(iteration, names) {
    if (names.length === 0) return void (metricResults = {})
    try {
      const all = await api.experimentResultsOf(project, env, id, iteration, names)
      metricResults = Object.fromEntries(all.map((r) => [r.metric.metric, r]))
    } catch (e) {
      metricResults = Object.fromEntries(names.map((m) => [m, { error: e.message }]))
    }
  }
  $effect(() => {
    if (!experiment || iteration == null || !extra) return void (extraResults = null)
    api.experimentResults(project, env, id, iteration, extra, changes).then((r) => (extraResults = r), (e) => (extraResults = { error: e.message }))
  })

  const secondary = $derived(experiment?.metrics.slice(1) ?? [])
  // Guardrails: a secondary metric that a variation moves the wrong way
  const guardrails = $derived(secondary.map((m) => metricResults[m]).filter((r) => r && !r.error).flatMap(guardrailWarnings))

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

  const primary = $derived(experiment?.metrics[0] ?? null)
  const primaryResults = $derived(primary && metricResults[primary] && !metricResults[primary].error ? metricResults[primary] : null)

  /** A secondary metric in short: each variation against the control (lift, interval, p, better or worse), or why
    * there is nothing to show. */
  function summary(r) {
    if (!r) return { note: 'Loading…' }
    if (r.error) return { note: r.error }
    const group = r.results.find((g) => g.sameUnit)
    if (!group) return { note: `Measured on other units than the experiment splits` }
    if (group.units === 0) return { note: 'No exposures yet' }
    const lower = r.better === 'lower'
    const rows = group.variations.filter((v) => !v.control).map((v) => ({
      ...v,
      verdict: v.pValue == null ? '' : v.pValue >= 0.05 ? 'flat' : (v.lift > 0) !== lower ? 'win' : 'loss'
    }))
    return { rows, lower }
  }

  /** What the primary metric says, in one line: a variation better or worse than the control (p < 0.05), no
    * difference yet, or why nothing can be said. */
  const verdict = $derived.by(() => {
    if (!experiment) return null
    if (!primary) return { kind: 'none', text: 'No metric chosen: edit the experiment to pick one.' }
    if (!primaryResults) return null
    const group = primaryResults.results.find((g) => g.sameUnit)
    if (!group) return { kind: 'none', text: `${primary} is measured on other units than the experiment splits.` }
    if (group.units === 0) return { kind: 'none', text: 'No exposures yet.' }
    const lower = primaryResults.better === 'lower'
    const control = group.variations.find((v) => v.control)
    const significant = group.variations.filter((v) => !v.control && v.pValue != null && v.lift != null && v.pValue < 0.05)
    const better = significant.filter((v) => (v.lift > 0) !== lower).sort((a, b) => (lower ? a.lift - b.lift : b.lift - a.lift))
    const worse = significant.filter((v) => (v.lift > 0) === lower)
    const units = `${group.units.toLocaleString()} ${group.unitKind} units`
    if (better.length) return { kind: 'win', variation: better[0], control: control?.variation, units }
    if (worse.length) return { kind: 'loss', variation: worse[0], control: control?.variation, units }
    return { kind: 'flat', text: `No significant difference on ${primary} yet`, units }
  })
  const signed = (x) => `${x > 0 ? '+' : ''}${(x * 100).toFixed(1)}%`
  const pText = (p) => (p < 0.001 ? 'p < 0.001' : `p = ${p.toFixed(3)}`)

  // How long the iteration shown ran, or runs
  function span(from, to) {
    const hours = Math.max(0, (to - from) / 3600000)
    if (hours < 1) return 'less than an hour'
    if (hours < 48) return `${Math.round(hours)} ${Math.round(hours) === 1 ? 'hour' : 'hours'}`
    return `${Math.round(hours / 24)} days`
  }
  const duration = $derived(
    run ? (run.stoppedAt ? `ran ${span(run.startedAt, run.stoppedAt)}, ${shortDate(run.startedAt)} – ${shortDate(run.stoppedAt)}`
      : `running ${span(run.startedAt, Date.now())}, since ${shortDate(run.startedAt)}`) : ''
  )

  const run = $derived(experiment?.iterations.find((i) => i.number === iteration))
  const snapshot = $derived(run?.snapshot)
  const last = $derived(experiment?.iterations[experiment.iterations.length - 1])

  // The colors of the variations shown: as the flag has them now (by key), else as the iteration recorded them
  const colors = $derived.by(() => {
    const shown = snapshot ?? last?.snapshot
    if (!shown) return []
    const flag = view?.flag?.config
    const now = (i) => (flag ? flag.colors?.[flag.keys.indexOf(shown.keys[i])] : null)
    return variationColors({ variations: shown.variations, colors: shown.variations.map((_, i) => now(i) || shown.colors?.[i] || '') })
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
  /** Whether the metric of that name is global (a blue globe before its name). */
  const globalName = (name) => isGlobal(metrics.find((m) => m.metric === name))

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
        ...(experiment.status === 'running' ? { control: last.snapshot.keys[Number(editing.control)] } : {})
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
      <div class="field">
        Primary metric
        <SearchSelect items={metrics} value={editing.primary} onchange={(v) => (editing.primary = v)} key={(m) => m.metric} text={(m) => m.metric}
          invalid={!!(last?.snapshot?.unitKind && metrics.find((m) => m.metric === editing.primary)?.unitKind !== last.snapshot.unitKind)}>
          {#snippet row(m)}
            <span class="metric-option" class:misfit={last?.snapshot?.unitKind && m.unitKind !== last.snapshot.unitKind}>
              <MetricName name={m.metric} global={isGlobal(m)} /> <span class="muted small">{m.unitKind}, {m.value}</span>
            </span>
          {/snippet}
        </SearchSelect>
      </div>
      <ScopeNote metric={metrics.find((m) => m.metric === editing.primary)} {project} {env} />
      {#if metrics.length > 1}
        <div class="field">
          Secondary metrics
          <MetricPicker {metrics} value={editing.secondary.filter((m) => m !== editing.primary)} onchange={(v) => (editing.secondary = v)}
            exclude={[editing.primary]} unit={last?.snapshot?.unitKind ?? null} {project} {env} />
        </div>
      {/if}

      {#if experiment.status === 'running'}
        <label class="field">
          Control
          <span class="with-eye"><select bind:value={editing.control} title={type === 'string' ? formatValue(last.snapshot.variations[Number(editing.control)]) : 'The variation the others are compared with; who gets what stays'}>
            {#each last.snapshot.weights.filter((w) => w.weight > 0) as w (w.variation)}
              <option value={String(w.variation)}>{variationLabel(last.snapshot.variations, w.variation, type)}</option>
            {/each}
          </select>
          {#if type === 'json'}<JsonEye value={last.snapshot.variations[Number(editing.control)]} />{/if}</span>
        </label>
      {/if}
      <div class="modal-actions">
        <button onclick={() => editDialog.close()}>Cancel</button>
        <button class="primary" disabled={!editing.name.trim()} onclick={saveEdit}>Save</button>
      </div>
  {/if}
  </dialog>

  <!-- What it is, how long it runs, which iteration is shown: the page shows one iteration -->
  <div class="experiment-sub">
    <a href={featureHash(project, env, experiment.feature)}>{experiment.feature}</a>
    {#if snapshot}→ <a href={featureHash(project, env, experiment.feature, experiment.rule)} title="This rule in the flag">{ruleLabel(snapshot)}</a>{/if}
    {#if duration}<span class="muted">· {duration}</span>{/if}
    {#if experiment.iterations.length > 1}
      <span class="muted">·</span>
      <select class="iteration-select" bind:value={iteration} aria-label="Iteration">
        {#each [...experiment.iterations].reverse() as i (i.number)}
          <option value={i.number}>Iteration {i.number}{i.number === last.number ? ' (latest)' : ''} · {shortDate(i.startedAt)}{i.stoppedAt ? ` – ${shortDate(i.stoppedAt)}` : ' – running'}</option>
        {/each}
      </select>
    {/if}
  </div>

  <!-- The answer first: the winner once stopped, else what the primary metric says -->
  {#if experiment.winner != null}
    <div class="verdict win">Winner: <b><VariationTag variations={last.snapshot.variations} index={experiment.winner} {type} /></b></div>
  {:else if verdict}
    <div class="verdict {verdict.kind}">
      {#if verdict.kind === 'win' || verdict.kind === 'loss'}
        <b><VariationTag variations={snapshot?.variations ?? []} index={verdict.variation.variation} {type} /></b>
        {verdict.kind === 'win' ? 'is better' : 'is worse'} than
        <VariationTag variations={snapshot?.variations ?? []} index={verdict.control} {type} /> on {primary}:
        <b>{signed(verdict.variation.lift)}</b>{#if verdict.variation.liftLow != null} <span class="muted">[{signed(verdict.variation.liftLow)}, {signed(verdict.variation.liftHigh)}]</span>{/if},
        {pText(verdict.variation.pValue)} <span class="muted">· {verdict.units}</span>
      {:else}
        {verdict.text}{#if verdict.units}{' '}<span class="muted">· {verdict.units}</span>{/if}
      {/if}
    </div>
  {/if}

  <section class="card results">
    <h2>Results</h2>
    {#each guardrails as g}
      <div class="alert warn small">
        ⚠ <b><MetricName name={g.metric} global={globalName(g.metric)} /></b> {g.sure ? 'is worse' : 'is probably worse'} with
        <VariationTag variations={snapshot?.variations ?? []} index={g.variation} {type} /> than with
        <VariationTag variations={snapshot?.variations ?? []} index={g.control} {type} />:
        {g.lift > 0 ? '+' : ''}{(g.lift * 100).toFixed(1)}% (p {g.pValue < 0.001 ? '< 0.001' : `= ${g.pValue.toFixed(3)}`}){g.lower ? ', and lower is better' : ''}.
        A secondary metric guards against harm: check it before rolling the variation out.
        {#if !openMetrics[g.metric]}<button class="link small" onclick={() => (openMetrics[g.metric] = true)}>Show it</button>{/if}
      </div>
    {/each}

    {#if primary && snapshot}
      <h3 class="metric-title"><MetricName name={primary} global={globalName(primary)} /> <span class="muted small">primary</span></h3>
      {#if metricResults[primary]?.error}<div class="alert error">{metricResults[primary].error}</div>
      {:else if primaryResults}<ResultsTable results={primaryResults} variations={snapshot.variations} {type} {project} {env} />
        <SampleSize results={primaryResults} startedAt={run.startedAt} stoppedAt={run.stoppedAt ?? null} />
      {:else}<p class="muted">Loading…</p>{/if}
    {/if}

    <!-- The secondary metrics in short; a click unfolds one to its full table -->
    {#if secondary.length && snapshot}
      <h3 class="metric-title">Secondary metrics</h3>
      <table class="results-table metrics-summary">
        <thead><tr><th>Metric</th><th>Variation</th><th>Lift (95% interval)</th><th>p-value</th></tr></thead>
        <tbody>
          {#each secondary as name (name)}
            {@const sum = summary(metricResults[name])}
            {#if sum.note}
              <!-- Nothing to unfold -->
              <tr>
                <td><span class="fold"></span> <MetricName {name} global={globalName(name)} /></td><td colspan="3" class="muted">{sum.note}</td>
              </tr>
            {:else}
              {#each sum.rows as v, k (v.variation)}
                <tr class="clickable {v.verdict}" onclick={() => (openMetrics[name] = !openMetrics[name])}>
                  {#if k === 0}<td rowspan={sum.rows.length}><span class="fold">{openMetrics[name] ? '▾' : '▸'}</span> <MetricName {name} global={globalName(name)} />{#if sum.lower}<span
                    class="muted small"> · lower is better</span>{/if}</td>{/if}
                  <td><VariationTag variations={snapshot.variations} index={v.variation} {type} /></td>
                  <td>{#if v.lift == null}<span class="muted">—</span>{:else}<b>{signed(v.lift)}</b>{#if v.liftLow != null}
                    <span class="muted small">[{signed(v.liftLow)}, {signed(v.liftHigh)}]</span>{/if}{/if}</td>
                  <td>{#if v.pValue == null}<span class="muted">—</span>{:else}{v.pValue < 0.001 ? '< 0.001' : v.pValue.toFixed(3)}
                    {#if v.verdict === 'win'}<span class="badge win">better</span>{:else if v.verdict === 'loss'}<span class="badge loss">worse</span>{/if}{/if}</td>
                </tr>
              {/each}
            {/if}
            {#if openMetrics[name] && !sum.note}
              <tr class="unfolded"><td colspan="4"><ResultsTable results={metricResults[name]} variations={snapshot.variations} {type} {project} {env} /></td></tr>
            {/if}
          {/each}
        </tbody>
      </table>
    {/if}

    <!-- A metric the experiment does not track, looked at on demand -->
    {#if snapshot && metrics.some((m) => !experiment.metrics.includes(m.metric))}
      <div class="other-metric">
        <label>Look at another metric
          <select bind:value={extra}>
            <option value="">—</option>
            {#each metrics.filter((m) => !experiment.metrics.includes(m.metric)) as m (m.metric)}<option value={m.metric}>{metricLabel(m)}</option>{/each}
          </select>
        </label>
        {#if extra && extraResults?.error}<div class="alert error">{extraResults.error}</div>
        {:else if extra && extraResults}<ResultsTable results={extraResults} variations={snapshot.variations} {type} {project} {env} />{/if}
      </div>
    {/if}
  </section>

  <!-- What the iteration shown tested: reference, folded -->
  {#if snapshot}
    <details class="card foldable setup">
      <summary><div><h2>Setup</h2>
        <p class="muted">Rule, split, control, unit and metrics of iteration {run.number}{#if changed.some((d) => d.assigns)}{' '}<span class="changed">· {changed.filter((d) => d.assigns).map((d) => d.what).join(', ')} since iteration {run.number - 1}</span>{/if}</p></div></summary>
      <dl class="experiment-meta">
        {#if experiment.hypothesis}<dt>Hypothesis</dt><dd>{experiment.hypothesis}</dd>{/if}
        <dt>Rule</dt>
        <dd>
          <a href={featureHash(project, env, experiment.feature, experiment.rule)} title="This rule in the flag">{ruleLabel(snapshot)}</a>
          {#if snapshot.condition}<code class="small">{snapshot.condition}</code>
          {:else if defaultAudience(snapshot)}<span class="muted small">— {defaultAudience(snapshot)}</span>{/if}
          {#if run.stopReason === 'the rule was deleted'}<span class="muted small">(deleted)</span>{/if}
        </dd>
        <dt>Split</dt><dd>{#each snapshot.weights.filter((w) => w.weight > 0) as w, k}{k > 0 ? ' / ' : ''}<VariationTag variations={snapshot.variations} index={w.variation} {type} /> {w.weight / 1000}%{/each}</dd>
        <dt>Control</dt><dd><VariationTag variations={snapshot.variations} index={snapshot.control} {type} /></dd>
        <dt>Unit</dt><dd title={snapshot.seed != null ? `seed ${snapshot.seed}` : undefined}>{snapshot.bucketBy ?? `the key (${snapshot.unitKind})`}</dd>
        <dt>Metrics</dt><dd>{experiment.metrics.length ? `${experiment.metrics[0]} (primary)${experiment.metrics.slice(1).map((m) => `, ${m}`).join('')}` : '—'}</dd>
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
    </details>
  {/if}
{/if}
