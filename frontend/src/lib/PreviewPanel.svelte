<script>
  import { untrack } from 'svelte'
  import { api } from './api.js'
  import { formatValue, stripEmpty, variationLabel } from './flag.js'
  import { elementOf, isList } from './rules.js'

  /** "Who gets what": a context typed in here, evaluated by the server with the flag as edited (saved or not). */
  let { project, env, name, fields, type, config } = $props()

  // The context typed in, kept in the browser per project by attribute (customer.country...): another feature of
  // the project with the same attributes starts from it, and so does this one after a reload
  const storageKey = untrack(() => `abff.preview.${project}`)
  const stored = () => JSON.parse(localStorage.getItem(storageKey) ?? '{}')
  let values = $state(untrack(() => ({ ...JSON.parse(localStorage.getItem(`abff.preview.${project}.${name}`) ?? '{}'), ...stored() })))
  let result = $state(null)
  let errors = $state([])

  /** The JSON value of an input, or undefined when it is empty (the field has no value). */
  function json(field, input) {
    const text = input === undefined || input === null ? '' : String(input)
    if (text.trim() === '') return undefined
    if (field.type === 'int' || field.type === 'double') return Number(text)
    if (isList(field.type)) {
      const parts = text.split(',').map((p) => p.trim()).filter((p) => p !== '')
      return elementOf(field.type) === 'string' ? parts : parts.map(Number)
    }
    return text.trim()
  }

  const context = $derived(
    Object.fromEntries(
      fields
        .map((f) => [`${f.kind}.${f.name}`, json(f, values[`${f.kind}.${f.name}`])])
        .filter(([, v]) => v !== undefined)
    )
  )

  $effect(() => {
    const flag = stripEmpty(config)
    const ctx = context
    // Merged: the attributes of the project's other features stay
    localStorage.setItem(storageKey, JSON.stringify({ ...stored(), ...untrack(() => values) }))
    const timer = setTimeout(async () => {
      try {
        result = await api.evaluate(project, env, name, flag, ctx)
        errors = []
      } catch (e) {
        result = null
        errors = e.errors
      }
    }, 350)
    return () => clearTimeout(timer)
  })

  function reason(r) {
    if (r.reason === 'RuleMatch') return `rule ${r.ruleIndex + 1} matched`
    if (r.reason === 'TargetMatch') return 'targeted individually'
    if (r.reason === 'Fallthrough') return 'no rule matched: the default rule'
    if (r.reason === 'Off') return 'the flag is off'
    return r.reason
  }

  const kinds = $derived([...new Set(fields.map((f) => f.kind))])
</script>

<div class="preview-grid">
  {#each kinds as kind}
    <fieldset>
      <legend>{kind}</legend>
      {#each fields.filter((f) => f.kind === kind) as f}
        {@const key = `${f.kind}.${f.name}`}
        <label>
          <span>{f.name}{f.key ? ' (key)' : ''}</span>
          {#if f.type === 'int' || f.type === 'double'}
            <input type="number" step={f.type === 'int' ? '1' : 'any'} bind:value={values[key]} />
          {:else if f.type === 'date'}
            <input type="date" bind:value={values[key]} />
          {:else}
            <input bind:value={values[key]} placeholder={isList(f.type) ? 'a, b, c' : f.type} />
          {/if}
        </label>
      {/each}
    </fieldset>
  {/each}
</div>

{#if errors.length}
  <div class="alert warn small">Fix the flag to preview it: {errors.join('; ')}</div>
{:else if result}
  <div class="preview-result">
    Serves <b title={formatValue(config.variations[result.variation])}>{variationLabel(config.variations, result.variation, type)}</b>
    <span class="muted">— {reason(result)}{result.inExperiment ? ', in the experiment' : ''}</span>
  </div>
{/if}
