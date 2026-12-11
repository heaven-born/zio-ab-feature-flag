<script>
  import { api } from './api.js'

  /** The segments of an environment: named groups of contexts of one kind, by key, used by rules as `segment "name"`. */
  let { project, env, changes } = $props()

  let segments = $state(null)
  let kinds = $state([]) // kinds with a key attribute, from the features of the environment
  let error = $state(null)
  let editing = $state(null) // { name, kind, description, text, isNew, errors }

  $effect(() => {
    changes
    load()
  })

  async function load() {
    try {
      const [all, features] = await Promise.all([api.segments(project, env), api.features(project, env)])
      segments = all
      kinds = [...new Set(features.flatMap((f) => f.description.fields.filter((x) => x.key).map((x) => x.kind)))].sort()
      error = null
    } catch (e) {
      error = e.message
    }
  }

  const values = (text) => [...new Set(text.split(/[\s,]+/).map((v) => v.trim()).filter((v) => v !== ''))]

  function edit(segment) {
    editing = segment
      ? { ...segment, text: segment.values.join('\n'), isNew: false, errors: [] }
      : { name: '', kind: kinds[0] ?? '', description: '', text: '', isNew: true, errors: [] }
  }

  async function save() {
    const segment = { name: editing.name.trim(), kind: editing.kind.trim(), description: editing.description, values: values(editing.text) }
    try {
      try {
        segments = await api.saveSegment(project, env, segment)
      } catch (e) {
        if (e.status !== 409) throw e
        // Flags use it above (or in) running experiments: their results would mix two audiences
        const question = `This change affects running experiments:\n\n${e.errors.map((x) => `• ${x}`).join('\n')}\n\n` +
          'Saving starts a new iteration of each, so its results cover one audience. Save and start new iterations?'
        if (!confirm(question)) return
        segments = await api.saveSegment(project, env, segment, true)
      }
      editing = null
    } catch (e) {
      editing.errors = e.errors
    }
  }

  async function remove(segment) {
    if (!confirm(`Delete segment ${segment.name} in ${env}?`)) return
    try {
      await api.deleteSegment(project, env, segment.name)
      editing = null
      await load()
    } catch (e) {
      if (editing) editing.errors = e.errors
      else error = e.message
    }
  }
</script>

<div class="page-head">
  <h1>Segments <span class="muted env-title">of {project} in {env}</span></h1>
  <div class="spacer"></div>
  <button class="primary" onclick={() => edit(null)} disabled={editing?.isNew}>+ New segment</button>
</div>
<p class="muted">
  Named groups of contexts of one kind, by their key: beta testers, staff. A rule uses one as <code>segment "name"</code>;
  every flag of {project} in {env} can.
</p>

{#if error}<div class="alert error">{error}</div>{/if}

{#if editing}
  <section class="card segment-editor">
    <h2>{editing.isNew ? 'New segment' : editing.name}</h2>
    {#if editing.errors.length}
      <div class="alert error"><ul>{#each editing.errors as e}<li>{e}</li>{/each}</ul></div>
    {/if}
    <div class="form-grid">
      {#if editing.isNew}
        <label>Name <input bind:value={editing.name} placeholder="beta-testers" /></label>
      {/if}
      <label>
        Kind
        <input bind:value={editing.kind} list="segment-kinds" placeholder="customer" />
        <datalist id="segment-kinds">{#each kinds as kind}<option value={kind}></option>{/each}</datalist>
      </label>
      <label class="wide">Description <input bind:value={editing.description} placeholder="what this group is" /></label>
      <label class="wide">
        Keys ({values(editing.text).length})
        <textarea class="mono" rows="6" bind:value={editing.text} placeholder="one per line, or separated by commas"></textarea>
      </label>
    </div>
    <div class="row">
      <button class="primary" onclick={save}>Save</button>
      <button onclick={() => (editing = null)}>Cancel</button>
      {#if !editing.isNew}<div class="spacer"></div><button class="danger" onclick={() => remove(editing)}>Delete</button>{/if}
    </div>
  </section>
{/if}

{#if segments === null && !error}
  <p class="muted">Loading…</p>
{:else if segments && segments.length === 0 && !editing}
  <div class="empty"><h2>No segments of {project} in {env} yet</h2><p>Create one to reuse a group of contexts in rules.</p></div>
{:else if segments}
  <table class="features">
    <thead><tr><th>Segment</th><th>Kind</th><th>Keys</th><th>Description</th></tr></thead>
    <tbody>
      {#each segments as segment (segment.name)}
        <tr onclick={() => edit(segment)}>
          <td class="name">{segment.name}</td>
          <td><span class="tag">{segment.kind}</span></td>
          <td class="muted">{segment.values.length} · {segment.values.slice(0, 4).join(', ')}{segment.values.length > 4 ? '…' : ''}</td>
          <td class="muted">{segment.description}</td>
        </tr>
      {/each}
    </tbody>
  </table>
{/if}
