<script>
  import { api, featureHash } from './api.js'
  import { ago, formatValue, variationLabel } from './flag.js'

  let { env, changes } = $props()

  let features = $state(null)
  let error = $state(null)
  let query = $state('')

  $effect(() => {
    changes
    load()
  })

  async function load() {
    try {
      features = await api.features(env)
      error = null
    } catch (e) {
      error = e.message
    }
  }

  const shown = $derived(
    (features ?? []).filter((f) =>
      `${f.description.feature} ${f.service}`.toLowerCase().includes(query.trim().toLowerCase())
    )
  )

  function serving(flag) {
    const c = flag.config
    if (!c.on) return `serves ${variationLabel(c.variations, c.offVariation)}`
    const rules = c.rules.length === 1 ? '1 rule' : `${c.rules.length} rules`
    const fallthrough = c.fallthrough.rollout ? 'rollout' : variationLabel(c.variations, c.fallthrough.variation)
    return `${rules}, otherwise ${fallthrough}`
  }

  const open = (f) => (location.hash = featureHash(env, f.service, f.description.feature))
</script>

<div class="page-head">
  <h1>Features <span class="muted env-title">in {env}</span></h1>
  <input class="search" placeholder="Search features or services" bind:value={query} />
</div>

{#if error}
  <div class="alert error">{error}</div>
{/if}

{#if features === null && !error}
  <p class="muted">Loading…</p>
{:else if features && features.length === 0}
  <div class="empty">
    <h2>No features in {env} yet</h2>
    <p>Apps publish their features when they start with the SDK (<code>RemoteFlags.layer</code>), in their environment. Start one, e.g.</p>
    <pre>FLAGS_ENV={env} sbt "zioSdkExample/runMain org.bvakulenko.zio.abff.example.LiveMain"</pre>
  </div>
{:else if features}
  <table class="features">
    <thead>
      <tr><th>Feature</th><th>Type</th><th>Default</th><th>Flag</th><th>Serving</th><th>Published</th></tr>
    </thead>
    <tbody>
      {#each shown as f (`${f.service}/${f.description.feature}`)}
        <tr onclick={() => open(f)} class:removed={f.removedAt}>
          <td>
            <a href={featureHash(env, f.service, f.description.feature)} class="name">
              <span class="service">{f.service}</span><span class="sep">/</span>{f.description.feature}
            </a>
            {#if f.problems.length}<span class="badge warn" title={f.problems.join('\n')}>invalid</span>{/if}
            {#if f.removedAt}<span class="badge warn" title="The service publishes its features without this one">not in code</span>{/if}
          </td>
          <td><span class="tag">{f.description.variation.type}</span></td>
          <td class="mono">{formatValue(f.description.variation.default)}</td>
          <td>
            {#if !f.flag}<span class="badge">no flag</span>
            {:else if f.flag.config.on}<span class="badge on">on</span>
            {:else}<span class="badge off">off</span>{/if}
          </td>
          <td class="muted">{f.flag ? serving(f.flag) : 'the default'}</td>
          <td class="muted small" title={new Date(f.publishedAt).toLocaleString()}>{ago(f.publishedAt)}</td>
        </tr>
      {/each}
    </tbody>
  </table>
{/if}
