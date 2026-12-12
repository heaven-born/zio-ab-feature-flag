<script>
  import VariationTag from './VariationTag.svelte'
  import { getContext, untrack } from 'svelte'
  import { api, experimentHash } from './api.js'
  import { OPERATOR_LABELS, SEGMENT, operatorsOf, parseConditions, rulesText, usable, valueType } from './rules.js'
  import { TOTAL_WEIGHT, fieldRef, resolveField, variationColor, variationLabel, formatValue } from './flag.js'
  import ServeEditor from './ServeEditor.svelte'
  import ExperimentControls from './ExperimentControls.svelte'

  // The variations' colors, as the flag editor resolves them (picked, else the palette's)
  const colorContext = getContext('colors')
  const colorOf = (i) => colorContext?.of(i) ?? variationColor(i)

  let {
    rule = $bindable(), index = 0, count = 1, project, env, feature, fields, variations, type, segments, onmove, onremove,
    onduplicate = null, onmoveto = null, // the rule menu: a copy below it; to the top or the bottom
    bare = false, // only the conditions: no title, moving, removing or serve
    reach = null, // when evaluation never gets to it: { reach: 'never' | 'shadowed', by }
    labels = [], // how the rules of the flag are called, by index
    folding = null, // { collapsed, n }: Collapse all / Expand all, pressed n times
    focused = 0, // linked to (a tick, once the flag is shown): unfolded, scrolled to and lit up for a moment
    startFolded = false // folded when shown (a flag of many rules opens folded; a new rule opens unfolded)
  } = $props()

  const kinds = $derived([...new Set(fields.map((f) => f.kind))])

  // A running experiment owns its rule: who gets what (the condition, what it serves) waits for its stop
  const experiments = getContext('experiments')
  const locked = $derived(!bare && !!rule.id && !!experiments?.list.some((x) => x.rule === rule.id && x.status === 'running'))
  const lockedTitle = 'An experiment runs on this rule: stop it to change it'
  // Running experiments below this rule that it now takes contexts from (added, changed or moved above them)
  const takesFrom = $derived(bare ? [] : experiments?.above?.[index] ?? [])

  // Folded: only the condition and what the rule serves (the editors stay, hidden, with their state)
  let collapsed = $state(untrack(() => startFolded))
  let naming = $state(false) // the name being typed (an edit button opens the field)
  // Collapse all / Expand all pressed after it was shown (not before: a new rule opens unfolded)
  const shownAt = untrack(() => folding?.n ?? 0)
  $effect(() => {
    if ((folding?.n ?? 0) > shownAt) collapsed = folding.collapsed
  })

  // What is wrong with it, said on its folded line too (unfolded, the rule says it in full)
  const problem = $derived(
    check.state === 'error' ? 'The condition is invalid'
    : reach?.reach === 'never' ? 'This rule never applies: no context matches it'
    : reach?.reach === 'shadowed' ? 'This rule never applies: the rules above take everyone it matches'
    : takesFrom.length ? 'This rule takes users out of a running experiment below it'
    : null
  )

  // The rule menu (⋯): closes on a click outside it
  let menuOpen = $state(false)
  // Turned off: kept, skipped by evaluation
  function setOn(on) {
    rule.disabled = !on
  }

  let root = $state()
  let lit = $state(false)
  $effect(() => {
    if (!focused) return
    untrack(() => {
      collapsed = false
      lit = true
      setTimeout(() => root?.scrollIntoView({ block: 'center' }), 50)
      setTimeout(() => (lit = false), 1800)
    })
  })
  // What it serves: each variation (with its color) and, in a rollout, its share
  const serves = $derived(
    rule.rollout
      ? rule.rollout.weights.filter((w) => w.weight > 0)
          .map((w) => ({ i: w.variation, label: variationLabel(variations, w.variation, type), share: `${+(w.weight * 100 / TOTAL_WEIGHT).toFixed(2)}%` }))
      : [{ i: rule.variation ?? 0, label: variationLabel(variations, rule.variation ?? 0, type), share: '' }]
  )

  function blank() {
    // A comparable field first (the first field may be a list, which only has contains)
    const field = fields.find((f) => usable(f) && operatorsOf(f.type).includes('=')) ?? fields.find(usable)
    return { field: field ? `${field.kind}.${field.name}` : '', op: field ? operatorsOf(field.type)[0] : '=', value: '' }
  }

  // The editor starts from the rule as loaded; afterwards it writes the rule
  const initial = untrack(() => parseConditions(fields, rule.rule))
  let mode = $state(initial === null ? 'text' : 'builder')
  let conditions = $state(initial === null || initial.length === 0 ? [blank()] : initial)
  let builderError = $state(null)

  // In the builder, the conditions write the rule's text
  $effect(() => {
    if (mode !== 'builder') return
    const text = rulesText(fields, conditions)
    untrack(() => {
      if (rule.rule !== text) rule.rule = text
    })
  })

  // The server checks the rule against the feature's context while it is edited
  let check = $state({ state: 'idle', errors: [] })
  $effect(() => {
    const text = rule.rule
    if (!text.trim()) {
      check = { state: 'empty', errors: [] }
      return
    }
    check = { state: 'checking', errors: [] }
    const timer = setTimeout(async () => {
      try {
        const result = await api.checkRule(project, env, feature, text)
        if (rule.rule === text) check = result.errors.length ? { state: 'error', errors: result.errors } : { state: 'ok', errors: [] }
      } catch (e) {
        if (rule.rule === text) check = { state: 'error', errors: e.errors }
      }
    }, 300)
    return () => clearTimeout(timer)
  })

  function toBuilder() {
    const parsed = parseConditions(fields, rule.rule)
    if (parsed === null) {
      builderError = 'This rule uses or, parentheses or something else the builder cannot show: keep editing it as text.'
      return
    }
    builderError = null
    conditions = parsed.length ? parsed : [blank()]
    mode = 'builder'
  }

  function fieldChanged(condition) {
    if (condition.field === SEGMENT) {
      condition.op = 'in segment'
      condition.value = segments[0]?.name ?? ''
      return
    }
    const field = resolveField(fields, condition.field)
    if (condition.op === 'in segment') condition.value = ''
    if (field && !operatorsOf(field.type).includes(condition.op)) condition.op = operatorsOf(field.type)[0]
  }

  function insertField(e) {
    const ref = e.currentTarget.value
    if (!ref) return
    const field = resolveField(fields, ref)
    const name = field ? fieldRef(fields, field) : ref
    rule.rule = rule.rule && !rule.rule.endsWith(' ') ? `${rule.rule} ${name}` : `${rule.rule}${name}`
    e.currentTarget.value = ''
  }
</script>

<svelte:window onclick={(e) => menuOpen && !e.target.closest?.('.rule-menu') && (menuOpen = false)} />

<div class="rule" class:bare class:collapsed class:focused={lit} class:off={rule.disabled} bind:this={root}>
  <div class="rule-head">
    {#if !bare}
      <button class="icon fold" title={collapsed ? 'Expand the rule' : 'Collapse the rule'} aria-expanded={!collapsed}
        onclick={() => (collapsed = !collapsed)}>{collapsed ? '▸' : '▾'}</button>
      <!-- On or off: an off rule is kept and skipped (not while an experiment runs on it: stop it first) -->
      <label class="switch small rule-switch" title={locked ? lockedTitle : rule.disabled ? 'Off: evaluation skips this rule. Turn it on' : 'On. Turn it off to skip it, keeping it'}>
        <input type="checkbox" checked={!rule.disabled} disabled={locked} onchange={(e) => setOn(e.currentTarget.checked)} />
        <span class="slider"></span>
      </label>
      {#if collapsed}
        <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_static_element_interactions: the fold button does it by keyboard -->
        <div class="fold-summary" title="Expand the rule" onclick={() => (collapsed = false)}>
          <div><b>Rule {index + 1}</b>{#if rule.description?.trim()}{' '}{rule.description.trim()}{/if}{#if rule.disabled}<span class="badge off-badge">off</span>{/if}{#if
            problem}<span class="fold-warning" title={problem}>⚠</span>{/if}</div>
          <code class="small rule-summary">{rule.rule || '—'}</code>
          <div>
            <span class="muted small">→ {#each serves as x, k}{k > 0 ? ' / ' : ''}<VariationTag {variations} index={x.i} {type} />{x.share ? ` ${x.share}` : ''}{/each}</span>
            {#if locked}<span class="badge running">experiment running</span>{/if}
          </div>
        </div>
      {:else}
        <b>Rule {index + 1}</b>
        {#if rule.disabled}<span class="badge off-badge" title="Evaluation skips this rule">off</span>{/if}
      {/if}
      <span class="expanded-only">
        {#if naming}
          <!-- svelte-ignore a11y_autofocus: opened by a click on the edit button, to type the name -->
          <input class="rule-name" placeholder="name it…" value={rule.description ?? ''} autofocus
            oninput={(e) => (rule.description = e.currentTarget.value)} onblur={() => (naming = false)}
            onkeydown={(e) => (e.key === 'Enter' || e.key === 'Escape') && (naming = false)}
            title="A name for people: EU customers, beta testers" />
        {:else}
          {#if rule.description?.trim()}<span class="rule-title">{rule.description.trim()}</span>{/if}
          <button class="icon name-edit" title={rule.description?.trim() ? 'Rename the rule' : 'Name the rule: EU customers, beta testers'}
            onclick={() => (naming = true)}>✎</button>
        {/if}
        <span class="serve-label">Serve</span>
        <ServeEditor part="choice" bind:serve={rule} {variations} {fields} {type} {locked} />
      </span>
    {/if}
    <span class="check {check.state}">
      <!-- In the builder a valid rule needs no mark; problems still show -->{#if check.state === 'ok'}{#if mode !== 'builder'}✓ valid{/if}{:else if check.state === 'checking'}checking…{:else if check.state === 'empty'}add a condition{:else if check.state === 'error'}✕ invalid{/if}
    </span>
    <div class="spacer"></div>
    <div class="segmented expanded-only">
      <button class:active={mode === 'builder'} onclick={toBuilder}>Builder</button>
      <button class:active={mode === 'text'} onclick={() => (mode = 'text')}>Text</button>
    </div>
    {#if !bare}
      <button class="icon" disabled={index === 0} title="Move up" onclick={() => onmove(-1)}>↑</button>
      <button class="icon" disabled={index === count - 1} title="Move down" onclick={() => onmove(1)}>↓</button>
      <div class="rule-menu">
        <button class="icon" title="More" aria-haspopup="menu" aria-expanded={menuOpen} onclick={() => (menuOpen = !menuOpen)}>⋯</button>
        {#if menuOpen}
          <div class="menu" role="menu">
            {#if onduplicate}<button role="menuitem" onclick={() => { menuOpen = false; onduplicate() }}>Duplicate</button>{/if}
            {#if onmoveto}
              <button role="menuitem" disabled={index === 0} onclick={() => { menuOpen = false; onmoveto('top') }}>Move to top</button>
              <button role="menuitem" disabled={index === count - 1} onclick={() => { menuOpen = false; onmoveto('bottom') }}>Move to bottom</button>
            {/if}
            <hr />
            <button role="menuitem" class="danger-item" disabled={locked} title={locked ? lockedTitle : ''}
              onclick={() => { menuOpen = false; onremove() }}>Delete</button>
          </div>
        {/if}
      </div>
    {/if}
  </div>

  <div class="rule-body">
  <fieldset class="lockable" disabled={locked} title={locked ? lockedTitle : ''}>
  {#if mode === 'builder'}
    {#each conditions as condition, i}
      {@const field = condition.field === SEGMENT ? null : resolveField(fields, condition.field)}
      {@const type = field ? valueType(field, condition.op) : null}
      <div class="condition">
        <span class="joiner">{i === 0 ? 'If' : 'and'}</span>
        <select bind:value={condition.field} onchange={() => fieldChanged(condition)}>
          {#each kinds as kind}
            <optgroup label={kind}>
              {#each fields.filter((f) => f.kind === kind) as f}
                <option value="{f.kind}.{f.name}" disabled={!usable(f)}>
                  {f.name} · {f.type}{f.key ? ' · key' : ''}
                </option>
              {/each}
            </optgroup>
          {/each}
          <optgroup label="segments">
            <option value={SEGMENT}>in segment…</option>
          </optgroup>
        </select>
        {#if condition.field === SEGMENT}
          <select bind:value={condition.value}>
            {#if segments.length === 0}<option value="">no segments in {env}</option>{/if}
            {#each segments as segment}
              <option value={segment.name}>{segment.name} · {segment.kind} · {segment.values.length}</option>
            {/each}
          </select>
        {:else}
          <select bind:value={condition.op}>
            {#each field ? operatorsOf(field.type) : ['='] as op}<option value={op}>{OPERATOR_LABELS[op] ?? op}</option>{/each}
          </select>
          {#if condition.op === 'in'}
            <input bind:value={condition.value} placeholder="values, separated by commas" />
          {:else if type === 'date'}
            <input type="date" bind:value={condition.value} />
          {:else if type === 'string'}
            <input bind:value={condition.value}
              placeholder={condition.op.startsWith('version') ? 'version, e.g. 2.1.0' : condition.op === 'matches' ? 'regular expression' : 'text'} />
          {:else}
            <input type="number" step={type === 'int' ? '1' : 'any'} value={condition.value}
              oninput={(e) => (condition.value = e.currentTarget.value)} placeholder="number" />
          {/if}
        {/if}
        <button class="icon" disabled={conditions.length === 1} title="Remove condition" onclick={() => conditions.splice(i, 1)}>✕</button>
      </div>
    {/each}
    <button class="link" onclick={() => conditions.push(blank())}>+ and condition</button>
    {#if rule.rule}<div class="preview mono">{rule.rule}</div>{/if}
  {:else}
    <div class="text-rule">
      <textarea class="mono" rows="2" bind:value={rule.rule} placeholder={'age >= 18 and country in ["DE", "AT"]'}></textarea>
      <select onchange={insertField} title="Insert a field">
        <option value="">Insert field…</option>
        {#each kinds as kind}
          <optgroup label={kind}>
            {#each fields.filter((f) => f.kind === kind) as f}<option value="{f.kind}.{f.name}">{f.name} · {f.type}</option>{/each}
          </optgroup>
        {/each}
      </select>
    </div>
    <p class="muted small">
      Operators: <code>= != &gt; &gt;= &lt; &lt;=</code>, <code>in [..]</code>, <code>contains</code>,
      <code>startsWith</code>, <code>endsWith</code>, <code>matches</code>, <code>version(field) &gt;= "2.1"</code>,
      <code>segment "name"</code>, <code>and</code>, <code>or</code>, parentheses. Strings and dates
      (<code>"2025-01-31"</code>) in double quotes.
    </p>
    {#if builderError}<div class="field-error">{builderError}</div>{/if}
  {/if}
  </fieldset>

  {#if reach?.reach === 'never'}
    <p class="above-hint small">⚠ This rule matches no one: its conditions contradict each other.</p>
  {:else if reach?.reach === 'shadowed'}
    <p class="above-hint small">
      ⚠ This rule never applies: everyone it matches is already taken by {reach.by.map((j) => labels[j] ?? `Rule ${j + 1}`).join(' and ')} above.
      Move it up or narrow the rule above.
    </p>
  {/if}
  {#each takesFrom as x}
    <p class="above-hint small">
      ⚠ This rule takes users out of the experiment <a href={experimentHash(project, env, x.id)}>"{x.name}"</a> ({x.below}) below it. Saving starts a new iteration
      of the experiment, so its results don't mix the users before and after.
    </p>
  {/each}
  {#if check.state === 'error'}
    <ul class="field-error">{#each check.errors as e}<li>{e}</li>{/each}</ul>
  {/if}

  {#snippet experiment()}
    <ExperimentControls rule={rule.id ?? null} serve={rule} {variations} {type}
      label={rule.description?.trim() || `Rule ${index + 1}`} />
  {/snippet}
  {#if !bare && rule.rollout}
    <ServeEditor part="rollout" bind:serve={rule} {variations} {fields} {type} {locked} footer={experiment} />
  {:else if !bare}
    {@render experiment()}
  {/if}

  </div>
</div>
