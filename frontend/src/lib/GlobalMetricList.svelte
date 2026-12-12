<script>
  import { api } from './api.js'
  import { VALUE_TYPES } from './metricScope.js'

  /** The global metrics of the organization (OrganizationPage): one definition, and an explicit list of source
    * projects: only their events count, and only they may publish it, so a new service never changes an experiment
    * by itself. Their unit kind has global ids. */
  let { project, env } = $props()

  let metrics = $state(null)
  let kinds = $state([])
  let projects = $state([])
  let settings = $state(null)
  let error = $state(null)
  let editing = $state(null) // a global metric, new or edited, in a popup
  let dialog
  let busy = $state(false)

  const globalKinds = $derived(kinds.filter((k) => k.defined && k.keyScope === 'global'))

  $effect(() => {
    load()
  })

  async function load() {
    try {
      const [all, k, ps, s] = await Promise.all([api.globalMetrics(), api.kinds(), api.projects(), api.organizationSettings()])
      metrics = all
      kinds = k
      projects = ps
      settings = s
      error = null
    } catch (e) {
      error = e.message
    }
  }

  async function setHashed(hashed) {
    if (!confirm(`Every SDK must then send ${hashed ? 'hashed' : 'raw'} unit keys (hashUnitKeys = ${hashed}): batches of the others are refused. Change it?`)) {
      settings = { ...settings }
      return
    }
    try {
      settings = await api.saveOrganizationSettings({ ...settings, hashUnitKeys: hashed })
    } catch (e) {
      error = e.message
    }
  }

  async function setStrict(strict) {
    try {
      settings = await api.saveOrganizationSettings({ ...settings, strictMetrics: strict })
    } catch (e) {
      error = e.message
    }
  }

  function edit(m) {
    editing = m
      ? { name: m.metric, unitKind: m.unitKind, value: m.value, better: m.better, sources: [...m.sources], isNew: false, errors: [], before: m.sources }
      : { name: '', unitKind: globalKinds[0]?.name ?? '', value: 'conversion', better: 'higher', sources: [], isNew: true, errors: [], before: [] }
    dialog.showModal()
  }

  async function save() {
    busy = true
    try {
      metrics = await api.saveGlobalMetric(editing.name.trim(), {
        unitKind: editing.unitKind, value: editing.value, better: editing.better, sources: editing.sources
      })
      dialog.close()
    } catch (e) {
      editing.errors = e.errors ?? [e.message]
    } finally {
      busy = false
    }
  }

  async function remove() {
    if (!confirm(`Delete the global metric ${editing.name}?`)) return
    try {
      metrics = await api.deleteGlobalMetric(editing.name)
      dialog.close()
    } catch (e) {
      editing.errors = e.errors ?? [e.message]
    }
  }

  const added = $derived(editing && !editing.isNew ? editing.sources.filter((p) => !editing.before.includes(p)) : [])
</script>

<div class="page-head">
  <h2>Global metrics</h2>
  <div class="spacer"></div>
  <button class="primary" onclick={() => edit(null)} disabled={globalKinds.length === 0}
    title={globalKinds.length === 0 ? 'A global metric needs a kind with global ids (Contexts)' : ''}>+ New global metric</button>
</div>
<p class="muted">
  Metrics shared by the organization: an experiment of any project can use them, and counts the events of their
  <b>sources</b>, the projects listed here, never others: a project not listed may not publish the metric, so a new
  service never changes running experiments by itself. A global metric is measured on a kind with global ids
  (Contexts). Local metrics, a project's own, are on its Metrics page; one can be made global from there.
</p>

{#if settings}
  <label class="check-label strict">
    <input type="checkbox" checked={settings.strictMetrics} onchange={(e) => setStrict(e.currentTarget.checked)} />
    <span><b>Only defined metrics</b>: publications may only name metrics defined already (global here, local on a
      project's Metrics page, or by the API); an unknown name is refused instead of becoming a local metric.</span>
  </label>
  <label class="check-label strict">
    <input type="checkbox" checked={settings.hashUnitKeys} onchange={(e) => setHashed(e.currentTarget.checked)} />
    <span><b>Hashed unit keys</b>: SDKs send a hash of the kind and the key, never the ids themselves. The same for every
      service (<code>hashUnitKeys</code> of its AnalyticsConfig): hashed and raw keys never join, so a batch sent the other
      way is refused.</span>
  </label>
{/if}

{#if error}<div class="alert error">{error}</div>{/if}

{#if metrics === null && !error}
  <p class="muted">Loading…</p>
{:else if metrics && metrics.length === 0}
  <div class="alert">No global metrics yet.</div>
{:else if metrics}
  <table class="features">
    <thead><tr><th>Metric</th><th>Unit</th><th>Value</th><th>Better</th><th>Sources</th><th>Published (events, 7 days)</th></tr></thead>
    <tbody>
      {#each metrics as m (m.metric)}
        <tr onclick={() => edit(m)} title="Edit {m.metric}">
          <td class="name mono">{m.metric}</td>
          <td class="muted">{m.unitKind}</td>
          <td><span class="tag">{VALUE_TYPES[m.value] ?? m.value}</span></td>
          <td class="muted">{m.better === 'lower' ? '↓ lower' : '↑ higher'}</td>
          <td class="small">{#each m.sources as p}<span class="source">{p}</span>{:else}<span class="muted">none: nothing counts</span>{/each}</td>
          <td class="small">
            {#each m.published as p}<div>{p.project} <span class="muted">({p.environment})</span>{p.events7d == null ? '' : ` · ${p.events7d.toLocaleString()}`}</div>{:else}<span class="muted">nobody yet</span>{/each}
          </td>
        </tr>
      {/each}
    </tbody>
  </table>
{/if}

<dialog bind:this={dialog} class="modal" onclose={() => (editing = null)}>
  {#if editing}
    <h2>{editing.isNew ? 'New global metric' : `Global metric ${editing.name}`}</h2>
    {#if editing.errors.length}<div class="alert error"><ul>{#each editing.errors as e}<li>{e}</li>{/each}</ul></div>{/if}
    <div class="form-grid">
      {#if editing.isNew}
        <!-- svelte-ignore a11y_autofocus -->
        <label class="wide">Name, as the code has it <input bind:value={editing.name} placeholder="Revenue" autofocus /></label>
        <label>Unit kind (global ids)
          <select bind:value={editing.unitKind}>{#each globalKinds as k}<option value={k.name}>{k.name}</option>{/each}</select>
        </label>
        <label>Value
          <select bind:value={editing.value}>{#each Object.entries(VALUE_TYPES) as [v, label]}<option value={v}>{label}</option>{/each}</select>
        </label>
      {:else}
        <p class="muted small wide">{editing.unitKind}, {VALUE_TYPES[editing.value] ?? editing.value}: fixed once defined.</p>
      {/if}
      <label>Better
        <select bind:value={editing.better}><option value="higher">↑ higher</option><option value="lower">↓ lower</option></select>
      </label>
      <fieldset class="wide sources-pick">
        <legend>Sources <span class="small">— the projects whose events count, and which may publish it</span></legend>
        {#each projects as p}
          <label class="check-label"><input type="checkbox" bind:group={editing.sources} value={p} /> {p}</label>
        {/each}
      </fieldset>
      {#if added.length}
        <div class="alert warn small wide">
          Adding {added.join(', ')} changes the results of the experiments using {editing.name}, running or not: their
          events of it count from now on, for every iteration.
        </div>
      {/if}
    </div>
    <div class="modal-actions">
      {#if !editing.isNew}<button class="danger" onclick={remove}>Delete</button><div class="spacer"></div>{/if}
      <button onclick={() => dialog.close()}>Cancel</button>
      <button class="primary" disabled={busy || !editing.name.trim() || !editing.unitKind} onclick={save}>{editing.isNew ? 'Define' : 'Save'}</button>
    </div>
  {/if}
</dialog>
