<script>
  import { api, organizationHash } from './api.js'
  import { isGlobal, VALUE_TYPES } from './metricScope.js'
  import MetricName from './MetricName.svelte'

  /** The metrics of a project: its local ones (only its events count; defined by its publications or here) and the
    * global ones of the organization (their sources' events count; edited in Organization → Global metrics). */
  let { project, env } = $props()

  let metrics = $state(null)
  let kinds = $state([])
  let strict = $state(false)
  let error = $state(null)
  let editing = $state(null) // a new local metric, in a popup
  let dialog
  let busy = $state(false)
  let menuFor = $state(null) // the row whose "⋯" menu is open: scope + name

  const local = $derived((metrics ?? []).filter((m) => !isGlobal(m)))
  const global = $derived((metrics ?? []).filter(isGlobal))
  let rejections = $state([])

  async function clearRejections() {
    try {
      rejections = await api.clearRejections(project, env)
    } catch (e) {
      error = e.message
    }
  }

  $effect(() => {
    load()
  })

  async function load() {
    try {
      const [all, k, s, r] = await Promise.all([api.metrics(project, env), api.kinds(), api.organizationSettings(), api.rejections(project, env)])
      metrics = all
      rejections = r
      kinds = k.filter((x) => x.defined)
      strict = s.strictMetrics
      error = null
    } catch (e) {
      error = e.message
    }
  }

  async function setBetter(m, better) {
    try {
      const saved = await api.setLocalMetricBetter(project, env, m.metric, better)
      m.better = saved.better
    } catch (e) {
      error = e.message
    }
  }

  async function remove(m) {
    if (!confirm(`Delete the local metric ${m.metric} of ${project}?${strict ? '' : ' A service still publishing it defines it again.'}`)) return
    try {
      metrics = await api.deleteLocalMetric(project, env, m.metric)
      error = null
    } catch (e) {
      error = e.errors?.join(' ') ?? e.message
    }
  }

  async function promote(m) {
    if (!confirm(`Make ${m.metric} global? The local metrics ${m.metric} of every project become one global metric, those projects its sources: their experiments count each other's events of it.`)) return
    try {
      await api.promoteMetric(m.metric)
      await load()
    } catch (e) {
      error = e.errors?.join(' ') ?? e.message
    }
  }

  function create() {
    editing = { name: '', unitKind: kinds[0]?.name ?? '', value: 'conversion', better: 'higher', errors: [] }
    dialog.showModal()
  }

  async function save() {
    busy = true
    try {
      metrics = await api.saveLocalMetric(project, env, editing.name.trim(), { unitKind: editing.unitKind, value: editing.value, better: editing.better })
      dialog.close()
    } catch (e) {
      editing.errors = e.errors ?? [e.message]
    } finally {
      busy = false
    }
  }

  const here = (m) => m.published.filter((p) => p.project === project && p.environment === env)
  const events = (m) => {
    const ps = here(m)
    return ps.length === 0 ? null : ps.some((p) => p.events7d == null) ? '—' : ps.reduce((n, p) => n + p.events7d, 0).toLocaleString()
  }
</script>

<svelte:window onclick={(e) => menuFor && !e.target.closest?.('.row-menu') && (menuFor = null)}
  onkeydown={(e) => e.key === 'Escape' && (menuFor = null)} />

<div class="page-head">
  <div class="spacer"></div>
  <button class="primary" onclick={create}>+ New local metric</button>
</div>
<p class="muted">
  What experiments of {project} are judged by. <b>Local</b> metrics are {project}'s own: only the events {project}
  sends count. SDKs publish the metrics of the code when they start: a new name becomes a local metric here{strict ? ', unless only defined metrics may be published (it is so now: define it here first)' : ''}.
  <b>Global</b> metrics (marked with a blue globe) are the organization's: the events of their source projects count, whichever project runs the
  experiment; they are edited in <a href={organizationHash(project, env, 'metrics')}>Organization → Global metrics</a>.
</p>

{#if error}<div class="alert error">{error}</div>{/if}

{#if rejections.length}
  <div class="alert warn">
    <div class="rejections-head">
      <span>The server refused events of {project} in {env}: they count nowhere until the service is fixed.</span>
      <button onclick={clearRejections}>Clear</button>
    </div>
    <table class="rejections">
      <tbody>
        {#each rejections as r}
          <tr><td class="name">{r.service}</td><td>{r.reason}</td><td class="num">{r.events.toLocaleString()}</td>
            <td class="muted small">last {new Date(r.lastAt).toLocaleString()}</td></tr>
        {/each}
      </tbody>
    </table>
  </div>
{/if}

{#if metrics === null && !error}
  <p class="muted">Loading…</p>
{:else if metrics}
  {#if metrics.length === 0}
    <p class="muted">No metrics yet: start an app whose SDK has a metric family, or define one.</p>
  {:else}
    <table class="with-menus">
      <thead>
        <tr>
          <th>Metric</th><th>Unit</th><th>Value</th>
          <th title="Which way the metric improves: an experiment that moves it the other way gets a guardrail warning">Better</th>
          <th>Whose events count</th><th>Events in {env}, 7 days</th><th></th>
        </tr>
      </thead>
      <tbody>
        {#each [...local, ...global] as m (m.scope + m.metric)}
          <tr>
            <td class="mono">
              <MetricName name={m.metric} global={isGlobal(m)} />
            </td>
            <td class="muted">{m.unitKind}</td>
            <td><span class="tag">{VALUE_TYPES[m.value] ?? m.value}</span></td>
            <td>
              {#if isGlobal(m)}
                <span class="muted">{m.better === 'lower' ? '↓ lower' : '↑ higher'}</span>
              {:else}
                <select value={m.better} onchange={(e) => setBetter(m, e.currentTarget.value)}>
                  <option value="higher">↑ higher</option>
                  <option value="lower">↓ lower</option>
                </select>
              {/if}
            </td>
            <td class="small">
              {#if isGlobal(m)}
                {#each m.sources as p}<span class="source" class:mine={p === project}>{p}</span>{:else}<span class="muted">no sources: nothing counts</span>{/each}
                {#if !m.sources.includes(project)}<div class="muted">not {project}'s: it may not publish it</div>{/if}
              {:else}
                <span class="muted">{project} only</span>
              {/if}
            </td>
            <td>{events(m) ?? (isGlobal(m) ? '—' : 'not published here')}</td>
            <td class="actions">
              <div class="rule-menu row-menu">
                <button class="icon" title="More" aria-haspopup="menu" aria-expanded={menuFor === m.scope + m.metric}
                  onclick={() => (menuFor = menuFor === m.scope + m.metric ? null : m.scope + m.metric)}>⋯</button>
                {#if menuFor === m.scope + m.metric}
                  <div class="menu" role="menu">
                    {#if isGlobal(m)}
                      <button role="menuitem" title="Global metrics are edited in the organization"
                        onclick={() => { menuFor = null; location.hash = organizationHash(project, env, 'metrics') }}>Edit in Organization</button>
                    {:else}
                      {@const canPromote = kinds.find((k) => k.name === m.unitKind)?.keyScope === 'global'}
                      <button role="menuitem" disabled={!canPromote}
                        title={canPromote ? 'One global metric with the local ones of that name in other projects' : `${m.unitKind} has no global ids: a global metric needs them`}
                        onclick={() => { menuFor = null; promote(m) }}>Make global</button>
                      <hr />
                      <button role="menuitem" class="danger-item" onclick={() => { menuFor = null; remove(m) }}>Delete</button>
                    {/if}
                  </div>
                {/if}
              </div>
            </td>
          </tr>
        {/each}
      </tbody>
    </table>
  {/if}
{/if}

<dialog bind:this={dialog} class="modal" onclose={() => (editing = null)}>
  {#if editing}
    <h2>New local metric of {project}</h2>
    {#if editing.errors.length}<div class="alert error"><ul>{#each editing.errors as e}<li>{e}</li>{/each}</ul></div>{/if}
    <div class="form-grid">
      <!-- svelte-ignore a11y_autofocus -->
      <label class="wide">Name, as the code has it <input bind:value={editing.name} placeholder="FilterUsed" autofocus /></label>
      <label>Unit kind
        <select bind:value={editing.unitKind}>{#each kinds as k}<option value={k.name}>{k.name}</option>{/each}</select>
      </label>
      <label>Value
        <select bind:value={editing.value}>{#each Object.entries(VALUE_TYPES) as [v, label]}<option value={v}>{label}</option>{/each}</select>
      </label>
      <label>Better
        <select bind:value={editing.better}><option value="higher">↑ higher</option><option value="lower">↓ lower</option></select>
      </label>
      <p class="muted small wide">Local: only the events {project} sends count. Its unit kind and value type are fixed once defined.</p>
    </div>
    <div class="modal-actions">
      <button onclick={() => dialog.close()}>Cancel</button>
      <button class="primary" disabled={busy || !editing.name.trim() || !editing.unitKind} onclick={save}>Define</button>
    </div>
  {/if}
</dialog>
