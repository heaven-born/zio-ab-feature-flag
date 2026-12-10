<script>
  import { untrack } from 'svelte'

  let { value, onchange } = $props()

  let text = $state(untrack(() => JSON.stringify(value, null, 2)))
  let error = $state(null)

  // Follow the value when it changes from outside (a variation removed before this one, say)
  $effect(() => {
    const external = JSON.stringify(value)
    untrack(() => {
      let current
      try { current = JSON.stringify(JSON.parse(text)) } catch { current = null }
      if (current !== external) {
        text = JSON.stringify(value, null, 2)
        error = null
      }
    })
  })

  function input(e) {
    text = e.currentTarget.value
    try {
      onchange(JSON.parse(text))
      error = null
    } catch (err) {
      error = err.message
    }
  }
</script>

<div class="json-input">
  <textarea class="mono" rows={Math.min(10, text.split('\n').length)} value={text} oninput={input}></textarea>
  {#if error}<div class="field-error">Invalid JSON: {error}</div>{/if}
</div>
