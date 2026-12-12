<script>
  import { onMount } from 'svelte'
  import { api, organizationHash, experimentsHash, metricsHash, featureHash, listHash, parseHash, segmentsHash, subscribe } from './lib/api.js'
  import FeatureList from './lib/FeatureList.svelte'
  import FlagEditor from './lib/FlagEditor.svelte'
  import SegmentList from './lib/SegmentList.svelte'
  import OrganizationPage from './lib/OrganizationPage.svelte'
  import MetricList from './lib/MetricList.svelte'
  import ExperimentList from './lib/ExperimentList.svelte'
  import ExperimentPage from './lib/ExperimentPage.svelte'
  import JsonModal from './lib/JsonModal.svelte'

  const LAST_PROJECT = 'abff.project'
  const LAST_ENV = 'abff.environment'

  let route = $state(parseHash(location.hash))
  let projects = $state([])
  let environments = $state([])
  let loaded = $state(false)
  let connected = $state(false)
  // Bumped on every change in the current project and environment (and on reconnection, when changes may have been
  // missed): pages reload their data.
  let changes = $state(0)
  let loadError = $state(null)

  const project = $derived(route.project)
  const env = $derived(route.env)

  /** The last one picked, if it still exists, else the first. */
  const pick = (all, key) => (all.includes(localStorage.getItem(key)) ? localStorage.getItem(key) : all[0])

  async function load() {
    try {
      ;[projects, environments] = await Promise.all([api.projects(), api.environments()])
      loadError = null
      loaded = true
      if (!route.project || !route.env) {
        const p = route.project ?? pick(projects, LAST_PROJECT)
        const e = route.env ?? pick(environments, LAST_ENV)
        if (p && e) location.replace(listHash(p, e))
      }
    } catch (e) {
      loadError = e.message
    }
  }

  $effect(() => {
    if (project && projects.includes(project)) localStorage.setItem(LAST_PROJECT, project)
    if (env && environments.includes(env)) localStorage.setItem(LAST_ENV, env)
  })

  /** Asks for the name of a new project or environment and creates it; the name, or null. */
  async function createNew(what, create) {
    const name = prompt(`Name of the new ${what} (lowercase letters, digits, -):`, '')?.trim()
    if (!name) return null
    try {
      await create(name)
      await load()
      return name
    } catch (e) {
      alert(e.message)
      return null
    }
  }

  /** The list page of the current page (an experiment's is the experiments) in a project and an environment. */
  function listOf(project, env) {
    if (route.page === 'segments') return segmentsHash(project, env)
    if (route.page === 'metrics') return metricsHash(project, env)
    if (route.page === 'organization') return organizationHash(project, env, route.section)
    if (route.page === 'experiments' || route.page === 'experiment') return experimentsHash(project, env)
    return listHash(project, env)
  }

  /** Another environment: the same feature there, or the same list. */
  async function switchEnvironment(value) {
    if (value === '__new__') value = await createNew('environment', api.createEnvironment)
    if (!value) return
    location.hash = route.name ? featureHash(project, value, route.name) : listOf(project, value)
  }

  /** Another project: the same list (features, segments...) in the same environment. */
  async function switchProject(value) {
    if (value === '__new__') value = await createNew('project', api.createProject)
    if (!value) return
    location.hash = listOf(value, env)
  }

  onMount(() => {
    load()
    const onHash = () => (route = parseHash(location.hash))
    window.addEventListener('hashchange', onHash)
    const close = subscribe({
      onChange: (change) => {
        if (change.project === route.project && change.environment === route.env) changes++
      },
      onEnvironments: load,
      onProjects: load,
      onConnection: (open) => {
        if (open && !connected) {
          changes++
          load()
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
  <a class="brand" href={project && env ? listHash(project, env) : '#/'}>Feature flags</a>
  <div class="switches">
    <a class="org-link" class:active={route.page === 'organization'} href={organizationHash(project ?? '', env ?? '')}
      title="What every project and environment shares: the kinds of context, the global metrics">⚙ Organization</a>
    <label class="switch-field">
      <span>Project</span>
      <select value={project ?? ''} onchange={(e) => switchProject(e.currentTarget.value)}
        title="The features of a product, whichever apps use them">
        {#if project && !projects.includes(project)}<option value={project}>{project} (unknown)</option>{/if}
        {#each projects as name}<option value={name}>{name}</option>{/each}
        <option value="__new__">+ New project…</option>
      </select>
    </label>
    <label class="switch-field">
      <span>Environment</span>
      <select class:production={env?.startsWith('prod')} value={env ?? ''}
        onchange={(e) => switchEnvironment(e.currentTarget.value)} title="Every environment has its own flags">
        {#if env && !environments.includes(env)}<option value={env}>{env} (unknown)</option>{/if}
        {#each environments as name}<option value={name}>{name}</option>{/each}
        <option value="__new__">+ New environment…</option>
      </select>
    </label>
  </div>
  <span class="connection" class:live={connected} title="Changes on the server show up here live">
    {connected ? 'live' : 'reconnecting…'}
  </span>
</header>

<main>
  {#if loadError}
    <div class="alert error">{loadError}</div>
  {:else if !loaded || !project || !env}
    <p class="muted">Loading…</p>
  {:else if route.page === 'organization'}
    <OrganizationPage {project} {env} section={route.section} />
  {:else if !projects.includes(project)}
    <div class="alert error">There is no project '{project}'. Pick one at the top.</div>
  {:else if !environments.includes(env)}
    <div class="alert error">There is no environment '{env}'. Pick one at the top.</div>
  {:else if route.name}
    {#key `${project}/${env}/${route.name}`}
      <FlagEditor {project} {env} name={route.name} {changes} focus={route.query?.rule ?? null} tab={route.tab ?? 'targeting'} />
    {/key}
  {:else if route.page === 'experiment'}
    {#key `${project}/${env}/${route.id}`}
      <ExperimentPage {project} {env} id={route.id} {changes} from={route.query ?? {}} />
    {/key}
  {:else}
    <nav class="tabs">
      <a href={listHash(project, env)} class:active={!route.page}>Features</a>
      <a href={segmentsHash(project, env)} class:active={route.page === 'segments'}>Segments</a>
      <a href={metricsHash(project, env)} class:active={route.page === 'metrics'}>Metrics</a>
      <a href={experimentsHash(project, env)} class:active={route.page === 'experiments'}>Experiments</a>
    </nav>
    {#key `${project}/${env}/${route.page}/${JSON.stringify(route.query ?? {})}`}
      {#if route.page === 'segments'}
        <SegmentList {project} {env} {changes} />
      {:else if route.page === 'metrics'}
        <MetricList {project} {env} />
      {:else if route.page === 'experiments'}
        <ExperimentList {project} {env} {changes} query={route.query} />
      {:else}
        <FeatureList {project} {env} {changes} />
      {/if}
    {/key}
  {/if}
</main>

<JsonModal />
