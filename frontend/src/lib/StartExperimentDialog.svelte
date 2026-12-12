<script>
  import { api } from './api.js'
  import { isGlobal } from './metricScope.js'
  import ScopeNote from './ScopeNote.svelte'
  import MetricName from './MetricName.svelte'
  import MetricPicker from './MetricPicker.svelte'
  import SearchSelect from './SearchSelect.svelte'
  import ClickHint from './ClickHint.svelte'
  import JsonEye from './JsonEye.svelte'
  import { getContext } from 'svelte'
  import { keyField, variationColor, variationLabel } from './flag.js'
  import { changeText, differences, ruleLabel, shortDate, snapshotOf, splitLabel } from './experiments.js'

  /** Starts an experiment on the saved rollout of a rule (its id, or 'fallthrough') of a flag: a new one, or a stopped
    * one again as its next iteration (`open(experiment)`). Shows what it will test, and what changed since the last
    * iteration. `config`: the saved flag; `fields`: the feature's; `metrics`: those published. `last`: the latest
    * stopped experiment of the rule: a start on the rule runs it again, with a different experiment offered instead. */
  let { project, env, feature, rule, label, config, fields, metrics, type, onstarted, last = null } = $props()

  let dialog
  const colors = getContext('colors')
  let again = $state(null) // the stopped experiment run again
  let form = $state({ name: '', hypothesis: '', primary: '', secondary: [], control: '0', reshuffle: false })
  let error = $state(null)
  let busy = $state(false)

  const lastOf = (x) => x.iterations[x.iterations.length - 1]
  const saved = $derived(snapshotOf(config, rule))
  const served = $derived((saved?.weights ?? []).filter((w) => w.weight > 0).map((w) => w.variation))
  const key = $derived(keyField(fields))
  const keyLabel = $derived(key ? `${key.kind}.${key.name}` : 'the key')
  // Metrics identify a unit by the key of its kind: the rollout must bucket by a key attribute
  const bucketField = $derived(saved?.bucketBy
    ? fields.find((f) => `${f.kind}.${f.name}` === saved.bucketBy || (!saved.bucketBy.includes('.') && f.name === saved.bucketBy))
    : key)
  const notKey = $derived(saved && !bucketField?.key)
  const kindKey = $derived(bucketField && fields.find((f) => f.kind === bucketField.kind && f.key))

  /** A new experiment, or `experiment` (stopped) again: reshuffled by default, so units do not carry what they saw. */
  export function open(experiment = null) {
    again = experiment
    form = {
      name: label, // the rule's name (or Rule N, Default rule): the feature shows next to it anyway
      hypothesis: '',
      // A metric measured on the experiment's units: one on another kind would never join
      primary: (metrics.find((m) => !unitOf() || m.unitKind === unitOf()) ?? null)?.metric ?? '',
      secondary: [],
      control: String(experiment ? lastOf(experiment).snapshot.control : saved?.control ?? 0),
      reshuffle: !!experiment
    }
    if (!served.includes(Number(form.control))) form.control = String(served[0] ?? 0)
    error = null
    if (!dialog.open) dialog.showModal()
  }

  // What it will test: the saved rule, with the control picked and, when reshuffled, a new seed
  const planned = $derived(saved && { ...saved, control: Number(form.control), seed: form.reshuffle ? 'new' : saved.seed })
  const since = $derived(again && planned ? differences(lastOf(again).snapshot, planned, type, keyLabel) : [])

  // Its unit: the kind of the field it buckets by. The metrics that judge it must be measured on that kind, or
  // exposures and metric events never join.
  const unitOf = () => (saved?.bucketBy ? saved.bucketBy.split('.')[0] : key?.kind ?? null)
  const unit = $derived(unitOf())
  const fitting = $derived(metrics.filter((m) => !unit || m.unitKind === unit))
  const others = $derived(metrics.filter((m) => unit && m.unitKind !== unit))
  const judged = $derived(again ? again.metrics : [form.primary, ...form.secondary.filter((m) => m !== form.primary)].filter(Boolean))
  const metricOf = (name) => metrics.find((m) => m.metric === name)
  const misfits = $derived(judged.filter((m) => metricOf(m) && unit && metricOf(m).unitKind !== unit))
  const primaryMisfit = $derived(judged.length > 0 && misfits.includes(judged[0]))

  async function start() {
    busy = true
    try {
      const started = await api.startExperiment(project, env, feature, {
        rule,
        name: form.name,
        hypothesis: form.hypothesis,
        metrics: judged,
        control: planned.keys[Number(form.control)],
        reshuffle: form.reshuffle,
        ...(again ? { continue: again.id } : {})
      })
      dialog.close()
      onstarted?.(started)
    } catch (e) {
      error = e.message
    } finally {
      busy = false
    }
  }
</script>

<dialog bind:this={dialog} class="modal">
  {#if again}
    <h2>Run "{again.name}" again</h2>
    <p class="muted small">
      Last ran {shortDate(lastOf(again).startedAt)} – {shortDate(lastOf(again).stoppedAt)} (iteration {lastOf(again).number}).
      {again.hypothesis || 'No hypothesis.'} Judged by {#each again.metrics as name, i}{i > 0 ? ', ' : ''}<MetricName {name} global={isGlobal(metricOf(name))} />{:else}—{/each}.
      {#if last && again.id === last.id}
        <button class="link small" onclick={() => open(null)}>Start a different experiment instead</button>
      {/if}
    </p>
  {:else}
    <h2>Start an experiment on {label}</h2>
    {#if last}
      <button class="link small" onclick={() => open(last)}>← Run "{last.name}" again instead</button>
    {/if}
    <p class="muted">Its rollout splits the audience of the rule; every unit counts with the variation it sees first.</p>
    <label class="field">Name <input bind:value={form.name} /></label>
    <label class="field">
      Hypothesis
      <textarea rows="2" placeholder="Grid sells more than list" bind:value={form.hypothesis}></textarea>
    </label>
    <div class="field">
      Primary metric
      <SearchSelect items={[...fitting, ...others]} value={form.primary} onchange={(v) => (form.primary = v)}
        key={(m) => m.metric} text={(m) => m.metric} invalid={primaryMisfit}
        groups={others.length ? (m) => (m.unitKind === unit ? `Measured on ${unit}` : `Other units than ${unit}: no results`) : null}
        placeholder={`— pick a metric of ${unit ?? 'its units'} —`}>
        {#snippet row(m)}
          <span class="metric-option" class:misfit={unit && m.unitKind !== unit}>
            <MetricName name={m.metric} global={isGlobal(m)} /> <span class="muted small">{m.unitKind}, {m.value}</span>
          </span>
        {/snippet}
      </SearchSelect>
    </div>
    {#if primaryMisfit}
      <p class="field-error flush">
        {form.primary} is measured on {metricOf(form.primary).unitKind}, but the experiment splits {unit} units: it would never
        join. Pick a metric of {unit}, or change Bucket by in the rollout and save.
      </p>
    {/if}
    <ScopeNote metric={metricOf(form.primary)} {project} {env} />
    {#if metrics.length > 1}
      <div class="field">
        <span>Secondary metrics <span class="muted small" title="Guardrails: the page warns when a variation makes one worse">· guardrails</span></span>
        <MetricPicker {metrics} value={form.secondary.filter((m) => m !== form.primary)} onchange={(v) => (form.secondary = v)}
          exclude={[form.primary]} {unit} {project} {env} />
      </div>
    {/if}

  {/if}
  {#if rule === 'fallthrough'}
    <div class="alert warn small">
      Almost any rule added or changed above the default rule changes who reaches the experiment, so saving it starts
      a new iteration. On a rule of its own, placed first, the experiment runs undisturbed.
    </div>
  {/if}
  {#if planned}
    {#if again}
    <div class="will-run">
      <div class="small muted">Iteration {lastOf(again).number + 1} will test</div>
      <div>
        <b>{ruleLabel(planned)}</b>{#if planned.condition} <code class="small">{planned.condition}</code>{/if}:
        {splitLabel(planned, type)}, by {planned.bucketBy ?? keyLabel}{form.reshuffle ? ', units reshuffled' : ''}
      </div>
      <div class="small">
        {#if since.length === 0}
          Same as iteration {lastOf(again).number}.
        {:else}
          Changed since iteration {lastOf(again).number}:
          {#each since as d, i}{i > 0 ? '; ' : ' '}<span class:changed={d.assigns}>{changeText(d)}</span>{/each}
        {/if}
      </div>
      <div class="small muted">As the rule is saved; it stays so until the experiment stops.</div>
    </div>
    {/if}
    <div class="field">
      <span>Control <span class="muted small" title="The variation the others are compared with: what was served before">· the baseline</span></span>
      <span class="with-eye">
        <SearchSelect items={served} value={form.control} onchange={(v) => (form.control = v)} key={(v) => String(v)}
          text={(v) => variationLabel(planned.variations, Number(v), type)}>
          {#snippet row(v)}
            <span class="variation-name"><span class="swatch" style="background: {colors?.of(Number(v)) ?? variationColor(Number(v))}"></span>{variationLabel(planned.variations, Number(v), type)}</span>
          {/snippet}
        </SearchSelect>
        {#if type === 'json'}<JsonEye value={planned.variations[Number(form.control)]} />{/if}
      </span>
    </div>
    {#if misfits.length > 0 && (again || !primaryMisfit)}
      <div class="alert {primaryMisfit ? 'error' : 'warn'}">
        The experiment splits <b>{unit}</b> units, but {misfits.map((m) => `${m} is measured on ${metricOf(m).unitKind}`).join(', ')}:
        {primaryMisfit ? 'its primary metric would never join. Change Bucket by in the rollout and save, or start a different experiment.' : 'those metrics will show no results (marked red above).'}
      </div>
    {/if}
    <div class="check-row">
      <label class="check-label"><input type="checkbox" bind:checked={form.reshuffle} /> Reshuffle units</label>
      <ClickHint round>
        <span>A new random seed: every unit lands in a new bucket.</span>
        <span class="muted">{again
          ? 'Recommended: units would otherwise get what they saw last time.'
          : 'Units get new variations, not the ones the rollout gave them so far.'}</span>
      </ClickHint>
    </div>
  {:else}
    <div class="alert warn">The rule serves no percentage rollout now: give it one and save, then start.</div>
  {/if}
  {#if notKey}
    <div class="alert error">
      The rollout buckets by {saved.bucketBy ?? 'nothing'}, not by a key: metrics identify units by the key of their kind, so
      nothing would join. Change Bucket by to {kindKey ? `${kindKey.kind}.${kindKey.name}` : 'a key attribute'} in the rollout and save.
    </div>
  {/if}
  {#if error}<div class="alert error">{error}</div>{/if}
  <div class="modal-actions">
    <button onclick={() => dialog.close()}>Cancel</button>
    <button class="primary" disabled={busy || !planned || primaryMisfit || notKey || (!again && (!form.name.trim() || !form.primary))} onclick={start}>
      {again ? 'Run again' : 'Start'}
    </button>
  </div>
</dialog>
