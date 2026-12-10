<script>
  import { onMount } from 'svelte'
  import { api, featureHash, listHash, parseHash, segmentsHash, subscribe } from './lib/api.js'
  import FeatureList from './lib/FeatureList.svelte'
  import FlagEditor from './lib/FlagEditor.svelte'
  import SegmentList from './lib/SegmentList.svelte'

  const LAST_ENV = 'abff.environment'

  let route = $state(parseHash(location.hash))
  let environments = $state([])
  let connected = $state(false)
  // Bumped on every change in the current environment (and on reconnection, when changes may have been missed):
  // pages reload their data.
  let changes = $state(0)
  let envError = $state(null)

  const env = $derived(route.env)

  async function loadEnvironments() {
    try {
      environments = await api.environments()
      envError = null
      if (!route.env || !environments.includes(route.env)) {
        const last = localStorage.getItem(LAST_ENV)
        const fallback = environments.includes(last) ? last : environments[0]
        if (fallback && !route.env) location.replace(listHash(fallback))
      }
    } catch (e) {
      envError = e.message
    }
  }

  $effect(() => {
    if (env && environments.includes(env)) localStorage.setItem(LAST_ENV, env)
  })

  /** Switches environment, staying on the same feature (or the list). */
  async function switchTo(value) {
    if (value === '__new__') {
      const name = prompt('Name of the new environment (lowercase letters, digits, -):', '')?.trim()
      if (!name) return
      try {
        environments = await api.createEnvironment(name)
      } catch (e) {
        alert(e.message)
        return
      }
      value = name
    }
    location.hash = route.name
      ? featureHash(value, route.service, route.name)
      : route.page === 'segments'
        ? segmentsHash(value)
        : listHash(value)
  }

  onMount(() => {
    loadEnvironments()
    const onHash = () => (route = parseHash(location.hash))
    window.addEventListener('hashchange', onHash)
    const close = subscribe({
      onChange: (change) => {
        if (change.environment === route.env) changes++
      },
      onEnvironments: loadEnvironments,
      onConnection: (open) => {
        if (open && !connected) {
          changes++
          loadEnvironments()
        }
        connected = open
      }
    })
    return () => {
      window.removeEventListener('hashchange', onHash)
      close()
    }
  })
</script>

<header class="topbar">
  <a class="brand" href={env ? listHash(env) : '#/'}>Feature flags</a>
  <div class="env-switch">
    <span class="env-label">Environment</span>
    <select
      class:production={env?.startsWith('prod')}
      value={env ?? ''}
      onchange={(e) => switchTo(e.currentTarget.value)}
      title="Every environment has its own flags"
    >
      {#if env && !environments.includes(env)}<option value={env}>{env} (unknown)</option>{/if}
      {#each environments as name}<option value={name}>{name}</option>{/each}
      <option value="__new__">+ New environment…</option>
    </select>
  </div>
  <span class="connection" class:live={connected} title="Changes on the server show up here live">
    {connected ? 'live' : 'reconnecting…'}
  </span>
</header>

<main>
  {#if envError}
    <div class="alert error">{envError}</div>
  {:else if !env}
    <p class="muted">Loading…</p>
  {:else if environments.length && !environments.includes(env)}
    <div class="alert error">There is no environment '{env}'. Pick one at the top.</div>
  {:else if route.name}
    {#key `${env}/${route.service}/${route.name}`}
      <FlagEditor {env} service={route.service} name={route.name} {changes} />
    {/key}
  {:else}
    <nav class="tabs">
      <a href={listHash(env)} class:active={route.page !== 'segments'}>Features</a>
      <a href={segmentsHash(env)} class:active={route.page === 'segments'}>Segments</a>
    </nav>
    {#key `${env}/${route.page}`}
      {#if route.page === 'segments'}
        <SegmentList {env} {changes} />
      {:else}
        <FeatureList {env} {changes} />
      {/if}
    {/key}
  {/if}
</main>
