<script>
  import { api } from './api.js'

  /** The kinds of context of the organization: defined once, here; features, metrics and segments may only use these.
    * The same for every project and environment (OrganizationPage). */

  let kinds = $state(null)
  let error = $state(null)
  let editing = $state(null) // { name, keyScope, description, isNew, errors }, in a popup
  let dialog
  let busy = $state(false)

  const defined = $derived((kinds ?? []).filter((k) => k.defined))
  const sameKey = (a, b) => a && b && a.name === b.name && a.type === b.type
  const keyText = (k) => `${k.name} (${k.type})`
  /** Keys published features mark that the kind does not declare: their next publication is refused. */
  const conflicts = (kind) => kind.keysInUse.filter((u) => !sameKey(u.key, kind.key))
  const withConflicts = $derived(defined.filter((k) => conflicts(k).length))
  const undefinedInUse = $derived((kinds ?? []).filter((k) => !k.defined))

  $effect(() => {
    load()
  })

  async function load() {
    try {
      kinds = await api.kinds()
      error = null
    } catch (e) {
      error = e.message
    }
  }

  /** The key a kind's form starts with: its own, else the one its published features mark (when they agree). */
  function keyOf(kind) {
    const key = kind?.key ?? (kind?.keysInUse?.length === 1 ? kind.keysInUse[0].key : null)
    return { keyName: key?.name ?? '', keyType: key?.type ?? 'string' }
  }

  function edit(kind, name = '') {
    const inUse = kind ?? (kinds ?? []).find((k) => k.name === name)
    editing = kind
      ? { name: kind.name, keyScope: kind.keyScope, description: kind.description, ...keyOf(kind), keysInUse: kind.keysInUse, isNew: false, errors: [] }
      : { name, keyScope: 'project', description: '', ...keyOf(inUse), keysInUse: inUse?.keysInUse ?? [], isNew: true, errors: [] }
    dialog.showModal()
  }

  const close = () => dialog.close()

  async function save() {
    busy = true
    try {
      const key = editing.keyName.trim() ? { name: editing.keyName.trim(), type: editing.keyType } : null
      kinds = await api.saveKind(editing.name.trim(), { keyScope: editing.keyScope, description: editing.description, key })
      close()
    } catch (e) {
      editing.errors = e.errors ?? [e.message]
    } finally {
      busy = false
    }
  }

  async function remove() {
    if (!confirm(`Delete the kind ${editing.name}?`)) return
    try {
      kinds = await api.deleteKind(editing.name)
      close()
    } catch (e) {
      editing.errors = e.errors ?? [e.message]
    }
  }

  /** "shop (development): 5 features, 1 metric" */
  function use(u) {
    const parts = [[u.features, 'feature'], [u.metrics, 'metric'], [u.segments, 'segment']]
      .filter(([n]) => n > 0)
      .map(([n, what]) => `${n} ${what}${n > 1 ? 's' : ''}`)
    return `${u.project} (${u.environment}): ${parts.join(', ')}`
  }

  const SCOPES = {
    project: 'Each project has its own ids for it (a customer of one product). Its keys join only within a project.',
    global: 'The same ids in every project (a user signed in everywhere). Its keys can join across projects.'
  }
</script>

<div class="page-head">
  <h2>Kinds of context</h2>
  <div class="spacer"></div>
  <button class="primary" onclick={() => edit(null)}>+ New kind</button>
</div>
<p class="muted">
  The kinds of context the code evaluates features on (<code>ContextKind[Customer, "customer"]</code>), the same for every
  project and environment. Define them once: publishing features or metrics, or saving a segment, with a kind not defined
  here is refused.
</p>

{#if error}<div class="alert error">{error}</div>{/if}

{#if undefinedInUse.length}
  <div class="alert warn">
    In use but not defined (published before kinds were): define them, or the next publication using them is refused.
    {#each undefinedInUse as k}
      <div class="undefined-kind">
        <code>{k.name}</code> <span class="muted small">{k.usedBy.map(use).join('; ')}</span>
        <button onclick={() => edit(null, k.name)}>Define</button>
      </div>
    {/each}
  </div>
{/if}

{#if withConflicts.length}
  <div class="alert warn">
    Published features mark another key than their kind declares: their next publication is refused until the code
    uses the declared key.
    {#each withConflicts as k}
      <div class="undefined-kind">
        <code>{k.name}</code>
        <span class="muted small">declares {k.key ? keyText(k.key) : 'no key'};
          {conflicts(k).map((u) => `${keyText(u.key)} in ${u.features} feature${u.features > 1 ? 's' : ''} of ${u.projects.join(', ')}`).join('; ')}</span>
        <button onclick={() => edit(k)}>Edit</button>
      </div>
    {/each}
  </div>
{/if}

{#if kinds === null && !error}
  <p class="muted">Loading…</p>
{:else if kinds && defined.length === 0}
  <div class="empty"><h2>No kinds defined yet</h2><p>Define the kinds of context your code uses: customer, account…</p></div>
{:else if kinds}
  <table class="features">
    <thead><tr><th>Kind</th><th>Key</th><th>Ids</th><th>Description</th><th>Used by</th></tr></thead>
    <tbody>
      {#each defined as kind (kind.name)}
        <tr onclick={() => edit(kind)} title="Edit {kind.name}">
          <td class="name">{kind.name}</td>
          <td>{#if kind.key}<code>{kind.key.name}</code> <span class="muted small">{kind.key.type}</span>{:else}<span class="muted small">none: no segments, no targets</span>{/if}</td>
          <td><span class="tag" title={SCOPES[kind.keyScope]}>{kind.keyScope === 'global' ? 'global ids' : 'per project'}</span></td>
          <td class="muted">{kind.description}</td>
          <td class="muted small">{#if kind.usedBy.length}{#each kind.usedBy as u}<div>{use(u)}</div>{/each}{:else}nothing yet{/if}</td>
        </tr>
      {/each}
    </tbody>
  </table>
{/if}

<dialog bind:this={dialog} class="modal" onclose={() => (editing = null)}>
  {#if editing}
    <h2>{editing.isNew ? 'New kind' : `Kind ${editing.name}`}</h2>
    {#if editing.errors.length}
      <div class="alert error"><ul>{#each editing.errors as e}<li>{e}</li>{/each}</ul></div>
    {/if}
    <div class="form-grid">
      {#if editing.isNew}
        <!-- svelte-ignore a11y_autofocus -->
        <label class="wide">Name, as the code has it <input bind:value={editing.name} placeholder="customer" autofocus /></label>
      {/if}
      <fieldset class="wide">
        <legend>Key attribute</legend>
        <div class="key-fields">
          <label>Name <input bind:value={editing.keyName} placeholder="id" /></label>
          <label>Type
            <select bind:value={editing.keyType}><option value="string">string</option><option value="int">int</option></select>
          </label>
        </div>
        <p class="muted small">
          The stable id of what a context of it stands for, the same in every feature: <code>"{editing.keyName || 'id'}" -> Key(_.{editing.keyName || 'id'})</code>.
          Segments and individual targets list its values; features may mark only it as the key. Empty: no key, so no segments of it.
        </p>
        {#if editing.keysInUse.length}
          <p class="muted small">Published features mark: {editing.keysInUse.map((u) => `${keyText(u.key)} in ${u.features} feature${u.features > 1 ? 's' : ''}`).join('; ')}.</p>
        {/if}
      </fieldset>
      <fieldset class="wide">
        <legend>Ids</legend>
        {#each ['project', 'global'] as scope}
          <label class="radio" class:disabled={!editing.isNew}>
            <input type="radio" bind:group={editing.keyScope} value={scope} disabled={!editing.isNew} />
            <span><b>{scope === 'global' ? 'Global ids' : 'Per project'}</b> — {SCOPES[scope]}</span>
          </label>
        {/each}
        {#if !editing.isNew}<p class="muted small">Fixed once the kind is created: what its keys join with depends on it.</p>{/if}
      </fieldset>
      <label class="wide">Description <input bind:value={editing.description} placeholder="what it stands for" /></label>
    </div>
    <div class="modal-actions">
      {#if !editing.isNew}<button class="danger" onclick={remove}>Delete</button><div class="spacer"></div>{/if}
      <button onclick={close}>Cancel</button>
      <button class="primary" disabled={busy} onclick={save}>{editing.isNew ? 'Create' : 'Save'}</button>
    </div>
  {/if}
</dialog>
