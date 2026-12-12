<script>
  import { jsonView } from './jsonView.svelte.js'

  /** The JSON popup: the value formatted, its syntax highlighted. Mounted once, in the app. */
  let dialog = $state()
  let copied = $state(false)

  $effect(() => {
    if (jsonView.open && dialog && !dialog.open) dialog.showModal()
  })

  const text = $derived(jsonView.value === undefined ? '' : JSON.stringify(jsonView.value, null, 2))

  const escape = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
  // Keys, strings, numbers, booleans and null, as spans; the rest (brackets, commas) as is
  const highlighted = $derived(
    escape(text).replace(
      /("(?:\\.|[^"\\])*")(\s*:)?|\b(true|false)\b|\bnull\b|-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?/g,
      (m, str, colon, bool) =>
        str ? (colon ? `<span class="j-key">${str}</span>${colon}` : `<span class="j-str">${str}</span>`)
        : bool ? `<span class="j-bool">${m}</span>`
        : m === 'null' ? `<span class="j-null">${m}</span>`
        : `<span class="j-num">${m}</span>`
    )
  )

  async function copy() {
    await navigator.clipboard.writeText(text)
    copied = true
    setTimeout(() => (copied = false), 1500)
  }
</script>

<dialog bind:this={dialog} class="modal json-modal" onclose={() => (jsonView.open = false)}
  onclick={(e) => e.target === dialog && dialog.close()}>
  {#if jsonView.open}
    <!-- eslint-disable-next-line svelte/no-at-html-tags: escaped above -->
    <pre class="json-view">{@html highlighted}</pre>
    <div class="modal-actions">
      <button onclick={copy}>{copied ? 'Copied' : 'Copy'}</button>
      <button class="primary" onclick={() => dialog.close()}>Close</button>
    </div>
  {/if}
</dialog>
