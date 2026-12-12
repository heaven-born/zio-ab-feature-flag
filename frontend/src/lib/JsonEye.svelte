<script>
  import { showJson } from './jsonView.svelte.js'

  /** An eye next to a list of JSON variations: shows the JSON of the one picked (the list names it "#2 json"). */
  let { value } = $props()
</script>

<button class="icon json-eye" title="Show the JSON of this variation" aria-label="Show the JSON"
  onclick={(e) => { e.preventDefault(); e.stopPropagation(); showJson(value) }}>
  <svg viewBox="0 0 24 24" width="16" height="16" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"
    ><path d="M1 12s4-7 11-7 11 7 11 7-4 7-11 7S1 12 1 12z" /><circle cx="12" cy="12" r="3" /></svg>
</button>
