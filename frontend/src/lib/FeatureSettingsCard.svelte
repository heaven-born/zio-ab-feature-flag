<script>
  import { untrack } from 'svelte'
  import { api } from './api.js'

  /** What people say of a feature, for all its environments: a description, tags and links. Saved on its own (not
    * with the flag, which is per environment). `settings`: as saved; `onsaved(view)`. */
  let { project, env, feature, settings, onsaved } = $props()

  const fromSaved = (s) => ({
    description: s?.description ?? '',
    tags: (s?.tags ?? []).join(', '),
    links: (s?.links ?? []).map((l) => ({ ...l }))
  })
  let form = $state(untrack(() => fromSaved(settings)))
  let errors = $state([])
  let saving = $state(false)
  let saved = $state(false)

  const toSettings = (f) => ({
    description: f.description,
    tags: f.tags.split(/[,\s]+/).map((t) => t.trim()).filter(Boolean),
    links: f.links.filter((l) => l.url.trim() !== '')
  })
  const changed = $derived(JSON.stringify(toSettings(form)) !== JSON.stringify(toSettings(fromSaved(settings))))

  async function save() {
    saving = true
    try {
      const view = await api.saveFeatureSettings(project, env, feature, toSettings(form))
      errors = []
      form = fromSaved(view.settings)
      saved = true
      setTimeout(() => (saved = false), 2000)
      onsaved?.(view)
    } catch (e) {
      errors = e.errors ?? [e.message]
    } finally {
      saving = false
    }
  }
</script>

<section class="card">
  <h2>About</h2>
  <p class="muted">For people, in every environment of {project}: what the feature is for, tags to find it by, links.</p>
  {#if errors.length}<div class="alert error"><ul>{#each errors as e}<li>{e}</li>{/each}</ul></div>{/if}
  <label class="field">Description
    <textarea rows="3" bind:value={form.description} placeholder="What the feature does and why"></textarea>
  </label>
  <label class="field">Tags
    <input bind:value={form.tags} placeholder="e.g. checkout, team-growth" />
  </label>
  <div class="field">
    Links
    {#each form.links as link, i}
      <div class="link-row">
        <input placeholder="Title (Ticket, Design...)" bind:value={link.title} />
        <input placeholder="https://..." bind:value={link.url} />
        <button class="icon" title="Remove" onclick={() => form.links.splice(i, 1)}>✕</button>
      </div>
    {/each}
    <div><button class="small" onclick={() => form.links.push({ title: '', url: '' })}>+ Add link</button></div>
  </div>
  <!-- Shown once something is typed: a greyed Save under empty fields reads as a disabled form -->
  {#if changed || saved}
    <div class="row">
      {#if changed}
        <button class="primary" disabled={saving} onclick={save}>Save</button>
        <button disabled={saving} onclick={() => (form = fromSaved(settings))}>Discard</button>
      {/if}
      {#if saved && !changed}<span class="muted small">Saved</span>{/if}
    </div>
  {/if}
</section>
