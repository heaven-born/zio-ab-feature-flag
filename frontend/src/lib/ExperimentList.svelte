<script>
  import { untrack } from 'svelte'
  import { api, experimentHash, experimentsHash, featureHash } from './api.js'
  import { defaultAudience, ruleLabel, shortDateTime, titleIfClipped } from './experiments.js'

  /** The experiments of a project in an environment, running and stopped, with a search: by name, feature, rule,
    * hypothesis or metric. `query`: from the address (q, status, feature, rule), so a rule can link to its own. */
  let { project, env, changes, query = {}, embedded = false } = $props() // embedded: in a feature's page, no title

  let experiments = $state(null)
  let error = $state(null)
  let search = $state(untrack(() => query.q ?? ''))
  let status = $state(untrack(() => query.status ?? 'all'))
  const feature = $derived(query.feature ?? null)
  const rule = $derived(query.rule ?? null)
  // The list as filtered now: an experiment opened from it links back to it
  // The list as filtered now: an experiment opened from it links back to it (`in: feature`: the feature's tab)
  const filters = $derived({ q: search.trim(), status: status === 'all' ? '' : status, feature, rule, in: embedded ? 'feature' : '' })

  $effect(() => {
    changes
    load()
  })

  async function load() {
    try {
      experiments = await api.experiments(project, env)
      error = null
    } catch (e) {
      error = e.message
    }
  }

  const current = (x) => x.iterations[x.iterations.length - 1]

  const shown = $derived(
    (experiments ?? [])
      .filter((x) => status === 'all' || x.status === status)
      .filter((x) => !feature || x.feature === feature)
      .filter((x) => !rule || x.rule === rule)
      .filter((x) => {
        const words = search.trim().toLowerCase()
        if (!words) return true
        const s = current(x).snapshot
        const text = [x.name, x.feature, x.hypothesis, ruleLabel(s), s.condition ?? '', ...x.metrics].join(' ').toLowerCase()
        return words.split(/\s+/).every((w) => text.includes(w))
      })
      .sort((a, b) => (a.status === b.status ? current(b).startedAt - current(a).startedAt : a.status === 'running' ? -1 : 1))
  )

  /** Drops a filter of the address (feature, rule). */
  function without(key) {
    const { [key]: _, ...rest } = { ...query, q: search, status: status === 'all' ? '' : status }
    if (key === 'feature') delete rest.rule
    // In a feature's tab, the rule is the only filter of the address
    location.hash = embedded ? featureHash(project, env, feature, null, 'experiments') : experimentsHash(project, env, rest)
  }
</script>

{#if feature && rule}
  <a href={featureHash(project, env, feature, rule)}>← back to the rule</a>
{/if}
<div class="page-head" class:hidden={embedded}>
  <h1>Experiments <span class="muted env-title">of {project} in {env}</span></h1>
</div>

<div class="experiments-filters">
  <input class="search" placeholder="Search by name, feature, rule, hypothesis, metric" bind:value={search} />
  <select bind:value={status}>
    <option value="all">running and stopped</option>
    <option value="running">running</option>
    <option value="stopped">stopped</option>
  </select>
  {#if feature && !embedded}<span class="chip">feature {feature}<button title="All features" onclick={() => without('feature')}>×</button></span>{/if}
  {#if rule}<span class="chip">{rule === 'fallthrough' ? 'default rule' : `rule ${rule}`}<button title="All rules" onclick={() => without('rule')}>×</button></span>{/if}
</div>

{#if error}<div class="alert error">{error}</div>{/if}

{#if experiments === null && !error}
  <p class="muted">Loading…</p>
{:else if experiments && experiments.length === 0}
  <div class="empty">
    <h2>No experiments in {env} yet</h2>
    <p>Start one from a rule of a flag that serves a percentage rollout: <b>Start experiment</b>.</p>
  </div>
{:else if experiments}
  <table class="features">
    <thead>
      <tr><th>Experiment</th><th>Status</th><th>Feature</th><th title="Who the experiment splits: the condition of its rule">Audience</th><th>Primary metric</th><th>Started</th><th>Iterations</th></tr>
    </thead>
    <tbody>
      {#each shown as x (x.id)}
        {@const s = current(x).snapshot}
        <tr onclick={() => (location.hash = experimentHash(project, env, x.id, filters))}>
          <td>
            <a class="name" href={experimentHash(project, env, x.id, filters)}>{x.name}</a>
          </td>
          <td><span class="badge {x.status}">{x.status}</span></td>
          <td><a href={featureHash(project, env, x.feature)} onclick={(e) => e.stopPropagation()}>{x.feature}</a></td>
          <td class="rule-cell">
            {#if s.condition}<div class="clip small mono" use:titleIfClipped>{s.condition}</div>
            {:else if defaultAudience(s)}<div class="clip small muted" use:titleIfClipped>{defaultAudience(s)}</div>
            {:else}<i class="muted" title="The default rule: the contexts no rule matches">everyone else</i>{/if}
          </td>
          <td>{x.metrics[0] ?? '—'}</td>
          <td class="muted small">{shortDateTime(current(x).startedAt)}{#if current(x).stoppedAt} – {shortDateTime(current(x).stoppedAt)}{/if}</td>
          <td>{x.iterations.length}</td>
        </tr>
      {/each}
    </tbody>
  </table>
  {#if shown.length === 0}<p class="muted">No experiment matches.</p>{/if}
{/if}
