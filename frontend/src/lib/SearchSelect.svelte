<script>
  /** A select with a search, for long lists: the field shows the picked item (rendered by `row`); a click opens a
    * popup with a search box and the items matching it (by `text`), picked by a click or Enter; Escape or a click
    * outside closes it. `groups`: optional, `(item) => label` to group items (in the order they come);
    * `invalid`: the field marked red. */
  let {
    items,
    value,
    onchange,
    key = (item) => item,
    text = (item) => String(item),
    row,
    groups = null,
    placeholder = '— pick —',
    invalid = false,
    title = null
  } = $props()

  let open = $state(false)
  let query = $state('')
  let active = $state(0)
  let root
  let search

  // By index: an item may itself be falsy (variation 0)
  const pickedAt = $derived(items.findIndex((i) => key(i) === value))
  const matches = $derived(items.filter((i) => text(i).toLowerCase().includes(query.trim().toLowerCase())))

  function toggle() {
    open = !open
    if (open) {
      query = ''
      active = Math.max(0, matches.findIndex((i) => key(i) === value))
      queueMicrotask(() => search?.focus())
    }
  }

  function pick(item) {
    onchange(key(item))
    open = false
  }

  function onkey(e) {
    if (e.key === 'ArrowDown') { active = Math.min(active + 1, matches.length - 1); e.preventDefault() }
    else if (e.key === 'ArrowUp') { active = Math.max(active - 1, 0); e.preventDefault() }
    else if (e.key === 'Enter') { if (matches[active]) pick(matches[active]); e.preventDefault() }
    else if (e.key === 'Escape') { open = false; e.stopPropagation(); e.preventDefault() }
  }

  const groupOf = (i) => (groups ? groups(matches[i]) : null)
</script>

<svelte:window onclick={(e) => open && !root?.contains(e.target) && (open = false)} />

<div class="search-select" bind:this={root}>
  <button type="button" class="search-select-field" class:invalid class:open {title} aria-haspopup="listbox" aria-expanded={open} onclick={toggle}>
    {#if pickedAt >= 0}{@render row(items[pickedAt])}{:else}<span class="muted">{placeholder}</span>{/if}
    <span class="caret">▾</span>
  </button>
  {#if open}
    <div class="search-select-popup">
      <input bind:this={search} bind:value={query} placeholder="Search…" oninput={() => (active = 0)} onkeydown={onkey} />
      <ul role="listbox">
        {#each matches as item, i (key(item))}
          {#if groups && groupOf(i) && (i === 0 || groupOf(i - 1) !== groupOf(i))}<li class="group">{groupOf(i)}</li>{/if}
          <!-- svelte-ignore a11y_click_events_have_key_events -->
          <li role="option" aria-selected={key(item) === value} class:active={i === active} class:picked={key(item) === value}
            onclick={() => pick(item)} onmouseenter={() => (active = i)}>
            {@render row(item)}
          </li>
        {:else}
          <li class="muted small">Nothing matches “{query.trim()}”</li>
        {/each}
      </ul>
    </div>
  {/if}
</div>
