<script>
  import { api, featureHash } from './api.js'
  import JsonLink from './JsonLink.svelte'
  import { ago, formatValue, shortValue, variationLabel } from './flag.js'

  let { project, env, changes } = $props()

  let features = $state(null)
  let error = $state(null)
  let query = $state('')
  let tag = $state(null) // a tag clicked: only the features that have it

  $effect(() => {
    changes
    load()
  })

  async function load() {
    try {
      features = await api.features(project, env)
      error = null
    } catch (e) {
      error = e.message
    }
  }

  // The search matches the name, the tags and the description (About, in the feature's settings)
  const matches = (f, q) =>
    !q ||
    f.description.feature.toLowerCase().includes(q) ||
    (f.settings?.tags ?? []).some((t) => t.includes(q)) ||
    (f.settings?.description ?? '').toLowerCase().includes(q)
  const shown = $derived(
    (features ?? []).filter((f) => matches(f, query.trim().toLowerCase()) && (!tag || (f.settings?.tags ?? []).includes(tag)))
  )

  function serving(flag, type) {
    const c = flag.config
    if (!c.on) return `serves ${variationLabel(c.variations, c.offVariation, type)}`
    const rules = c.rules.length === 1 ? '1 rule' : `${c.rules.length} rules`
    const fallthrough = c.fallthrough.rollout ? 'rollout' : variationLabel(c.variations, c.fallthrough.variation, type)
    return `${rules}, otherwise ${fallthrough}`
  }

  const open = (f) => (location.hash = featureHash(project, env, f.description.feature))
</script>

<div class="page-head">
  <h1>Features <span class="muted env-title">of {project} in {env}</span></h1>
  <input class="search" placeholder="Search by name, tag or description" bind:value={query} />
</div>
{#if tag}
  <div class="experiments-filters">
    <span class="chip">tag {tag}<button title="All tags" onclick={() => (tag = null)}>×</button></span>
  </div>
{/if}

{#if error}
  <div class="alert error">{error}</div>
{/if}

{#if features === null && !error}
  <p class="muted">Loading…</p>
{:else if features && features.length === 0}
  <div class="empty">
    <h2>No features of {project} in {env} yet</h2>
    <p>Features are published from the code that declares them (its <code>ProjectManifest</code>), with sbt:</p>
    <pre>sbt "zioSdkExample/featuresPublish {env}"</pre>
  </div>
{:else if features}
  <table class="features">
    <thead>
      <tr><th>Feature</th><th>Type</th><th title="What the code serves when the flag cannot be evaluated">Fallback</th><th>Flag</th><th>Serving</th><th>Published</th></tr>
    </thead>
    <tbody>
      {#each shown as f (f.description.feature)}
        <tr onclick={() => open(f)} class:removed={f.removedAt}>
          <td>
            <a href={featureHash(project, env, f.description.feature)} class="name">{f.description.feature}</a>
            {#if f.problems.length}<span class="badge warn" title={f.problems.join('\n')}>invalid</span>{/if}
            {#if f.removedAt}<span class="badge warn" title="The last publication of all features (featuresPublish --prune) did not have it">not in code</span>{/if}
            {#if f.settings?.tags?.length}
              <div class="feature-tags">
                {#each f.settings.tags as t}<button class="tag-chip" class:active={tag === t} title="Only the features tagged {t}"
                  onclick={(e) => { e.stopPropagation(); tag = tag === t ? null : t }}>{t}</button>{/each}
              </div>
            {/if}
          </td>
          <td><span class="tag">{f.description.variation.type}</span></td>
          <td class="mono" title={f.description.variation.type === 'json' ? undefined : formatValue(f.description.variation.fallback)}>{#if f.description.variation.type === 'json'}<JsonLink
            value={f.description.variation.fallback} />{:else}{shortValue(f.description.variation.fallback)}{/if}</td>
          <td>
            {#if !f.flag}<span class="badge">no flag</span>
            {:else if f.flag.config.on}<span class="badge on">on</span>
            {:else}<span class="badge off">off</span>{/if}
          </td>
          <td class="muted">{f.flag ? serving(f.flag, f.description.variation.type) : 'the fallback'}</td>
          <td class="muted small" title={new Date(f.publishedAt).toLocaleString()}>{ago(f.publishedAt)}</td>
        </tr>
      {/each}
    </tbody>
  </table>
{/if}
