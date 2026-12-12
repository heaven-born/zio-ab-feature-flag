<script>
  import { listHash, organizationHash } from './api.js'
  import ContextKinds from './ContextKinds.svelte'
  import GlobalMetricList from './GlobalMetricList.svelte'

  /** What the whole organization shares, every project and environment: the kinds of context and the global metrics.
    * Opened from the top bar; `project` and `env` are only where it was opened from, to go back. */
  let { project, env, section = 'contexts' } = $props()
</script>

<a class="back" href={listHash(project, env)}>← {project} in {env}</a>
<div class="page-head">
  <h1>Organization <span class="muted env-title">shared by every project and environment</span></h1>
</div>
<nav class="tabs">
  <a href={organizationHash(project, env, 'contexts')} class:active={section === 'contexts'}>Contexts</a>
  <a href={organizationHash(project, env, 'metrics')} class:active={section === 'metrics'}>Global metrics</a>
</nav>

{#if section === 'metrics'}
  <GlobalMetricList {project} {env} />
{:else}
  <ContextKinds />
{/if}
