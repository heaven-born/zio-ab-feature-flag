<script>
  import MetricName from './MetricName.svelte'
  import { isGlobal, scopeNote } from './metricScope.js'

  /** Picks several metrics out of many (the secondary metrics of an experiment): the picked ones as chips, removed by
    * their ×; a search adds more, one by one (a click, or Enter for the highlighted one). `exclude`: names not
    * offered (the primary metric); `unit`: the kind the experiment splits, a metric of another kind marked (its
    * results would be empty). */
  let { metrics, value = [], onchange, exclude = [], unit = null, project, env, placeholder = 'Search metrics to add…' } = $props()

  let query = $state('')
  let open = $state(false)
  let active = $state(0)
  let input

  const misfit = (m) => !!(unit && m && m.unitKind !== unit)
  const metricOf = (name) => metrics.find((m) => m.metric === name)
  const matches = $derived(
    metrics
      .filter((m) => !value.includes(m.metric) && !exclude.includes(m.metric))
      .filter((m) => m.metric.toLowerCase().includes(query.trim().toLowerCase()))
      // those that join with the experiment's units first
      .sort((a, b) => Number(misfit(a)) - Number(misfit(b)))
      .slice(0, 8)
  )

  /** Adds it and closes the list (typing, a click or ↓ opens it again). */
  function add(m) {
    onchange([...value, m.metric])
    query = ''
    active = 0
    open = false
  }

  const remove = (name) => onchange(value.filter((x) => x !== name))

  function key(e) {
    if (e.key === 'ArrowDown') { active = Math.min(active + 1, matches.length - 1); open = true; e.preventDefault() }
    else if (e.key === 'ArrowUp') { active = Math.max(active - 1, 0); e.preventDefault() }
    else if (e.key === 'Enter') { if (matches[active]) add(matches[active]); e.preventDefault() }
    else if (e.key === 'Escape' && open) { open = false; e.stopPropagation(); e.preventDefault() }
  }
</script>

<div class="metric-picker">
  {#if value.length}
    <div class="chips">
      {#each value as name (name)}
        <span class="chip" class:misfit={misfit(metricOf(name))}
          title={misfit(metricOf(name)) ? `Measured on ${metricOf(name).unitKind}, not ${unit}: it will show no results` : scopeNote(metricOf(name), project, env)}>
          <MetricName {name} global={isGlobal(metricOf(name))} />
          <button class="chip-x" title="Remove {name}" onclick={() => remove(name)}>×</button>
        </span>
      {/each}
    </div>
  {/if}
  <div class="picker-search">
    <input bind:this={input} bind:value={query} {placeholder} onfocus={() => (open = true)} onclick={() => (open = true)}
      onblur={() => setTimeout(() => (open = false), 150)} oninput={() => { open = true; active = 0 }} onkeydown={key} />
    {#if open && matches.length}
      <ul class="picker-list" role="listbox">
        {#each matches as m, i (m.metric)}
          <!-- svelte-ignore a11y_click_events_have_key_events -->
          <li role="option" aria-selected={i === active} class:active={i === active} class:misfit={misfit(m)}
            onmousedown={(e) => e.preventDefault()} onclick={() => add(m)} onmouseenter={() => (active = i)}>
            <MetricName name={m.metric} global={isGlobal(m)} />
            <span class="muted small">{m.unitKind}, {m.value}{misfit(m) ? ` — not ${unit}: no results` : ''}</span>
          </li>
        {/each}
      </ul>
    {:else if open && query.trim()}
      <ul class="picker-list"><li class="muted small">No metric matches “{query.trim()}”</li></ul>
    {/if}
  </div>
</div>
