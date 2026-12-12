<script>
  import { showJson } from './jsonView.svelte.js'

  /** "json", a link to a JSON value in the popup: where a JSON variation is named (its value would not fit). A click
    * does nothing else (no folded rule or row unfolds). */
  let { value, label = 'json' } = $props()
</script>

<button class="link json-link" title="Show the JSON" onclick={(e) => { e.preventDefault(); e.stopPropagation(); showJson(value) }}>{label}</button>
