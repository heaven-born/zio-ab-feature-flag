<script>
  import { api, organizationHash } from './api.js'

  /** The segments of an environment: named groups of contexts of one kind, by key, used by rules as `segment "name"`. */
  let { project, env, changes } = $props()

  let segments = $state(null)
  let kinds = $state([]) // the kinds of context defined (Contexts), with a key attribute here first
  let error = $state(null)
  let editing = $state(null) // { name, kind, description, text, isNew, errors }, shown in a popup
  let dialog
  let busy = $state(false)

  $effect(() => {
    changes
    load()
  })

  async function load() {
    try {
      const [all, features, defined] = await Promise.all([api.segments(project, env), api.features(project, env), api.kinds()])
      segments = all
      // A segment lists keys of the key its kind declares; rules can use it in features that have that key
      const keyed = new Set(features.flatMap((f) => f.description.fields.filter((x) => x.key).map((x) => x.kind)))
      kinds = defined.filter((k) => k.defined).map((k) => ({ name: k.name, key: k.key, used: keyed.has(k.name) }))
        .sort((a, b) => Number(!!b.key) - Number(!!a.key) || Number(b.used) - Number(a.used) || a.name.localeCompare(b.name))
      error = null
    } catch (e) {
      error = e.message
    }
  }

  const values = (text) => [...new Set(text.split(/[\s,]+/).map((v) => v.trim()).filter((v) => v !== ''))]

  function edit(segment) {
    editing = segment
      ? { ...segment, text: segment.values.join('\n'), isNew: false, errors: [] }
      : { name: '', kind: kinds.find((k) => k.key)?.name ?? '', description: '', text: '', isNew: true, errors: [] }
    dialog.showModal()
  }

  const close = () => dialog.close() // its close event clears `editing`

  const kindOf = (name) => kinds.find((k) => k.name === name)
  /** Values that are no keys of the kind's declared type (an int key: whole numbers only). */
  const misfits = (kind, text) => kind?.key?.type === 'int' ? values(text).filter((v) => !/^-?[0-9]{1,19}$/.test(v)) : []

  async function save() {
    busy = true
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
      close()
    } catch (e) {
      editing.errors = e.errors ?? [e.message]
    } finally {
      busy = false
    }
  }

  async function remove(segment) {
    if (!confirm(`Delete segment ${segment.name} in ${env}?`)) return
    try {
      await api.deleteSegment(project, env, segment.name)
      close()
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
  <button class="primary" onclick={() => edit(null)}>+ New segment</button>
</div>
<p class="muted">
  Named groups of contexts of one kind, by their key: beta testers, staff. A rule uses one as <code>segment "name"</code>;
  every flag of {project} in {env} can.
</p>

{#if error}<div class="alert error">{error}</div>{/if}

<!-- Adding and editing a segment: a popup over the list (Esc or Cancel closes it, nothing saved) -->
<dialog bind:this={dialog} class="modal segment-dialog" onclose={() => (editing = null)}>
  {#if editing}
    <h2>{editing.isNew ? 'New segment' : `Segment ${editing.name}`}</h2>
    {#if editing.errors.length}
      <div class="alert error"><ul>{#each editing.errors as e}<li>{e}</li>{/each}</ul></div>
    {/if}
    <div class="form-grid">
      {#if editing.isNew}
        <!-- svelte-ignore a11y_autofocus -->
        <label>Name <input bind:value={editing.name} placeholder="beta-testers" autofocus /></label>
      {/if}
      <label title="The kind of context it groups: its keys are those of the key attribute of that kind">
        Kind
        <select bind:value={editing.kind}>
          {#if !kinds.some((k) => k.name === editing.kind)}<option value={editing.kind}>{editing.kind || '— choose a kind —'}</option>{/if}
          {#each kinds as kind}
            <option value={kind.name} disabled={!kind.key}>{kind.name}{kind.key ? ` · ${kind.key.name} (${kind.key.type})` : ' · declares no key'}</option>
          {/each}
        </select>
        {#if kindOf(editing.kind)?.key && !kindOf(editing.kind).used}
          <span class="small warn-text">No feature of {project} in {env} has {editing.kind}.{kindOf(editing.kind).key.name} yet: rules cannot use it until one does</span>
        {/if}
        {#if kinds.some((k) => !k.key)}<span class="small muted">A kind without a key has no segments: <a href={organizationHash(project, env)}>declare its key in Organization → Contexts</a></span>{/if}
        {#if kinds.length === 0}<span class="small">No kinds defined yet: <a href={organizationHash(project, env)}>define them in Organization → Contexts</a></span>{/if}
      </label>
      <label class="wide">Description <input bind:value={editing.description} placeholder="what this group is" /></label>
      <label class="wide">
        Keys{kindOf(editing.kind)?.key ? ` · ${editing.kind}.${kindOf(editing.kind).key.name}, ${kindOf(editing.kind).key.type}` : ''} ({values(editing.text).length})
        <textarea class="mono" class:invalid={misfits(kindOf(editing.kind), editing.text).length} rows="8" bind:value={editing.text}
          placeholder="one per line, or separated by commas"></textarea>
        {#if misfits(kindOf(editing.kind), editing.text).length}
          <span class="field-error flush">Not int: {misfits(kindOf(editing.kind), editing.text).slice(0, 5).join(', ')}{misfits(kindOf(editing.kind), editing.text).length > 5 ? '…' : ''}</span>
        {/if}
      </label>
    </div>
    <div class="modal-actions">
      {#if !editing.isNew}<button class="danger" onclick={() => remove(editing)}>Delete</button><div class="spacer"></div>{/if}
      <button onclick={close}>Cancel</button>
      <button class="primary" disabled={busy} onclick={save}>{editing.isNew ? 'Create' : 'Save'}</button>
    </div>
  {/if}
</dialog>

{#if segments === null && !error}
  <p class="muted">Loading…</p>
{:else if segments && segments.length === 0}
  <div class="empty"><h2>No segments of {project} in {env} yet</h2><p>Create one to reuse a group of contexts in rules.</p></div>
{:else if segments}
  <table class="features">
    <thead><tr><th>Segment</th><th>Kind</th><th>Keys</th><th>Description</th></tr></thead>
    <tbody>
      {#each segments as segment (segment.name)}
        <tr onclick={() => edit(segment)} title="Edit {segment.name}">
          <td class="name">{segment.name}</td>
          <td><span class="tag">{segment.kind}</span></td>
          <td class="muted">{segment.values.length} · {segment.values.slice(0, 4).join(', ')}{segment.values.length > 4 ? '…' : ''}</td>
          <td class="muted">{segment.description}</td>
        </tr>
      {/each}
    </tbody>
  </table>
{/if}
