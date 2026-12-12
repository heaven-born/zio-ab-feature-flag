<script>
  import JsonEye from './JsonEye.svelte'
  import VariationTag from './VariationTag.svelte'
  import JsonLink from './JsonLink.svelte'
  import { setContext, untrack } from 'svelte'
  import { api, listHash, featureHash } from './api.js'
  import { ago, clone, formatValue, newFlag, stripEmpty, variationLabel, variationColor, variationColors, setVariationColor, keyFields, shortValue } from './flag.js'
  import TargetsEditor from './TargetsEditor.svelte'
  import ExperimentList from './ExperimentList.svelte'
  import ColorPicker from './ColorPicker.svelte'
  import FeatureSettingsCard from './FeatureSettingsCard.svelte'
  import PreviewPanel from './PreviewPanel.svelte'
  import ExperimentControls from './ExperimentControls.svelte'
  import VariationsEditor from './VariationsEditor.svelte'
  import RuleEditor from './RuleEditor.svelte'
  import ServeEditor from './ServeEditor.svelte'

  let { project, env, name, changes, focus = null, tab = 'targeting' } = $props()

  let view = $state(null) // the feature from the server, with its saved flag
  let pending = $state(null) // a newer version from the server, while there are unsaved changes
  let loadError = $state(null)
  let draft = $state(null) // the flag being edited
  let original = $state('') // the draft as loaded, to tell unsaved changes
  let generation = $state(0) // remounts the editors when the draft is replaced
  let saving = $state(false)
  let saveErrors = $state([])
  let notice = $state(null)
  let segments = $state([])
  let nextKey = 0

  // The experiments of the flag, for the rules (ExperimentControls): starting or stopping one needs the flag saved
  const experiments = $state({ project, env, feature: name, list: [], metrics: [], fields: [], saved: null, above: {}, blocked: null, reload: () => load() })
  setContext('experiments', experiments)
  // The color of each variation of the draft (picked in Variations, else the palette's), for every part below
  const colors = $derived(draft ? variationColors(draft) : [])
  setContext('colors', { of: (i) => colors[i] ?? variationColor(i) })
  // The fallback in the code (served when the flag cannot be evaluated), and the variation with its value
  const fallback = $derived(view?.description.variation.fallback ?? null)
  const fallbackAt = $derived(draft ? draft.variations.findIndex((v) => JSON.stringify(v) === JSON.stringify(fallback)) : -1)
  // For each rule of the draft above a running experiment, the experiments it takes users from: saving starts
  // their next iteration (the server proves when an edit leaves their audience as it is)
  let audienceTimer
  $effect(() => {
    const flag = draft && stripEmpty(draft)
    const running = experiments.list.some((x) => x.status === 'running')
    clearTimeout(audienceTimer)
    if (!flag || !running || !view?.flag) {
      experiments.above = {}
      return
    }
    audienceTimer = setTimeout(async () => {
      try {
        const hints = {}
        for (const shift of await api.audience(project, env, name, flag))
          for (const i of shift.takers) (hints[i] ??= []).push({ id: shift.experiment, name: shift.name, below: shift.rule })
        experiments.above = hints
      } catch {
        experiments.above = {}
      }
    }, 400)
  })
  // The rules of the draft evaluation never gets to (matching nothing, or taken by rules above), by index
  let unreachable = $state({})
  let reachTimer
  $effect(() => {
    const flag = draft && stripEmpty(draft)
    clearTimeout(reachTimer)
    if (!flag || flag.rules.length === 0) {
      unreachable = {}
      return
    }
    reachTimer = setTimeout(async () => {
      try {
        unreachable = Object.fromEntries((await api.reach(project, env, name, flag)).map((r) => [r.index, r]))
      } catch {
        unreachable = {}
      }
    }, 400)
  })
  // Collapse all / Expand all: each press (n) folds or unfolds every rule; one can still be toggled on its own
  let folding = $state({ collapsed: false, n: 0 })
  // A flag of FOLD_FROM rules or more opens with them folded (they read as a list); rules added later open unfolded
  const FOLD_FROM = 3
  let foldedAtStart = new Set() // the keys of the rules folded when the flag was shown

  // A rule linked to (?rule= in the address, from an experiment): scrolled to and lit up once the flag is shown
  let focusTick = $state(0)
  let focusedDefault = $state(false)
  let focusedOnce = null // the rule already shown: live reloads of the flag do not scroll again
  // The off variation's ✎ (in the off notice) opens Variations, where the off variation's line blinks
  const keys = $derived(keyFields(fields)) // the attributes targets can use
  // How many contexts each variation targets (keys listed once each)
  const targetCounts = $derived.by(() => {
    const by = (draft?.variations ?? [])
      .map((_, i) => ({ i, n: new Set((draft.targets ?? []).filter((t) => t.variation === i).flatMap((t) => t.values)).size }))
      .filter((c) => c.n > 0)
    return { by, total: by.reduce((sum, c) => sum + c.n, 0) }
  })
  // A variation in short: a boolean or an enum by its value, others by index (their values may be long)
  const shortLabel = (i) => (type === 'boolean' || type === 'enum' ? shortValue(draft.variations[i]) : `#${i}`)
  let offAsked = $state(false)
  let offFlash = $state(false)
  $effect(() => {
    if (!offAsked || tab !== 'variations') return
    offAsked = false
    offFlash = true
    requestAnimationFrame(() => document.querySelector('.off-variation')?.scrollIntoView({ block: 'center' }))
    setTimeout(() => (offFlash = false), 1600)
  })
  $effect(() => {
    if (!focus || !view || !draft || focusedOnce === focus || tab !== 'targeting') return
    focusedOnce = focus
    untrack(() => {
      focusTick++
      if (focus === 'fallthrough') {
        focusedDefault = true
        setTimeout(() => {
          document.querySelector('section.card.focused')?.scrollIntoView({ block: 'center' })
          setTimeout(() => (focusedDefault = false), 1800)
        }, 50)
      }
    })
  })
  const fallthroughLocked = $derived(experiments.list.some((x) => x.rule === 'fallthrough' && x.status === 'running'))

  const type = $derived(view?.description.variation.type)


  // The tabs of the feature's page; Try it is a panel next to any of them
  const TABS = [
    { id: 'targeting', label: 'Targeting' },
    { id: 'variations', label: 'Variations' },
    { id: 'experiments', label: 'Experiments' },
    { id: 'context', label: 'Context' },
    { id: 'history', label: 'History' },
    { id: 'settings', label: 'Settings' }
  ]
  let trying = $state(false) // the Try it panel open
  // What each tab edits: a dot on the tab while it has unsaved changes
  const PARTS = { targeting: ['on', 'targets', 'rules', 'fallthrough'], variations: ['variations', 'offVariation'], settings: ['colors'] }
  const partOf = (text, keys) => {
    if (!text) return ''
    const config = JSON.parse(text)
    return JSON.stringify(keys.map((k) => config[k] ?? null))
  }
  const changedTab = (id) =>
    !!PARTS[id] && draft !== null && partOf(normalized(draft), PARTS[id]) !== partOf(original, PARTS[id])

  // The flag as text, its keys sorted: an edit undone (a rollout switched off and back on) is no change
  const sorted = (x) =>
    Array.isArray(x) ? x.map(sorted)
      : x && typeof x === 'object' ? Object.fromEntries(Object.keys(x).sort().map((k) => [k, sorted(x[k])]))
      : x
  const normalized = (config) => JSON.stringify(sorted(stripEmpty(config)))
  const dirty = $derived(draft !== null && normalized(draft) !== original)
  $effect(() => {
    experiments.saved = view?.flag?.config ?? null
    experiments.blocked = dirty ? 'Save or discard your changes first' : !view?.flag ? 'Create the flag first' : null
  })
  const fields = $derived(view?.description.fields ?? [])
  const kinds = $derived([...new Set(fields.map((f) => f.kind))])

  $effect(() => {
    changes
    untrack(() => load())
  })

  async function load() {
    try {
      const [fresh, allSegments, list, metrics] = await Promise.all([
        api.feature(project, env, name),
        api.segments(project, env),
        api.experiments(project, env, name),
        api.metrics(project, env)
      ])
      segments = allSegments
      experiments.list = list
      experiments.metrics = metrics
      experiments.fields = fresh.description.fields
      loadError = null
      if (view && dirty && fresh.flag?.version !== view.flag?.version) pending = fresh
      else apply(fresh)
    } catch (e) {
      loadError = e.message
    }
  }

  function apply(fresh) {
    const config = fresh.flag ? clone(fresh.flag.config) : newFlag(fresh.description)
    config.targets ??= []
    view = fresh
    pending = null
    if (draft === null || normalized(config) !== normalized(draft)) {
      config.rules.forEach((r) => (r._key = nextKey++))
      const fold = config.rules.length >= FOLD_FROM
      foldedAtStart = new Set(fold ? config.rules.map((r) => r._key) : [])
      folding = { collapsed: fold, n: folding.n }
      draft = config
      generation++
    }
    original = fresh.flag ? normalized(fresh.flag.config) : normalized(draft)
  }

  function discard() {
    draft = null
    saveErrors = []
    apply(view)
  }

  async function save() {
    saving = true
    saveErrors = []
    try {
      try {
        apply(await api.saveFlag(project, env, name, stripEmpty(draft)))
      } catch (e) {
        if (e.status !== 409) throw e
        // The edit changes who reaches running experiments: their results would mix two audiences
        const question = `This change affects running experiments:\n\n${e.errors.map((x) => `• ${x}`).join('\n')}\n\n` +
          'Saving starts a new iteration of each, so its results cover one audience. Save and start new iterations?'
        if (!confirm(question)) return
        apply(await api.saveFlag(project, env, name, stripEmpty(draft), true))
      }
      flash(`Saved: apps in ${env} get it now`)
    } catch (e) {
      saveErrors = e.errors
    } finally {
      saving = false
    }
  }

  async function deleteFlag() {
    if (!confirm(`Delete the flag of ${name} in ${env}? Apps will serve the fallback in the code again.`)) return
    try {
      await api.deleteFlag(project, env, name)
      draft = null
      apply(await api.feature(project, env, name))
      flash('Flag deleted')
    } catch (e) {
      saveErrors = e.errors
    }
  }

  async function deleteFeature() {
    if (!confirm(`Delete the feature ${name} and its flag in ${env}? Publishing it again brings it back, without a flag.`)) return
    try {
      await api.deleteFeature(project, env, name)
      location.hash = listHash(project, env)
    } catch (e) {
      saveErrors = e.errors
    }
  }

  function flash(message) {
    notice = message
    setTimeout(() => (notice = null), 2500)
  }


  function addRule() {
    draft.rules.push({ _key: nextKey++, rule: '', variation: draft.variations.length > 1 ? 1 : 0 })
  }

  // A copy of a rule, just below it: its own id (the server gives one) and name, no experiment
  function duplicate(index) {
    const copy = clone(draft.rules[index])
    delete copy.id
    copy._key = nextKey++
    if (copy.description?.trim()) copy.description = `${copy.description.trim()} (copy)`
    if (copy.rollout) {
      delete copy.rollout.experiment
      delete copy.rollout.startedAt
      delete copy.rollout.control
    }
    draft.rules.splice(index + 1, 0, copy)
  }

  function moveTo(index, where) {
    const [rule] = draft.rules.splice(index, 1)
    if (where === 'top') draft.rules.unshift(rule)
    else draft.rules.push(rule)
  }

  function move(index, by) {
    const [rule] = draft.rules.splice(index, 1)
    draft.rules.splice(index + by, 0, rule)
  }
</script>

<!-- A click outside the Try it panel (but for its button, which toggles it) closes it -->
<svelte:window onclick={(e) => trying && !e.target.closest?.('.try-panel, [data-try-toggle]') && (trying = false)} />


{#if loadError && !view}
  <a href={listHash(project, env)}>← Features</a>
  <div class="alert error">{loadError}</div>
{:else if !view || !draft}
  <p class="muted">Loading…</p>
{:else}
<div class="feature-page">
  <div class="toolbar">
    <a href={listHash(project, env)} class="back">← Features</a>
    <h1>{name}</h1>
    <span class="tag">{view.description.variation.type}</span>
    <span class="env-chip" class:production={env.startsWith('prod')}>{env}</span>
    <div class="spacer"></div>
    {#if notice}<span class="notice">{notice}</span>{/if}
    <label class="switch" title="An off flag serves its off variation, whatever the rules">
      <input type="checkbox" bind:checked={draft.on} />
      <span class="slider"></span>
      <span>{draft.on ? 'On' : 'Off'}</span>
    </label>
    <button class:active={trying} data-try-toggle onclick={() => (trying = !trying)} title="What the flag, as edited here, serves for a context">Try it</button>
    <button disabled={!dirty} onclick={discard}>Discard</button>
    <!-- The mark sticks out to the right of Save: it does not shift the toolbar when it shows -->
    <span class="save-wrap">
      <button class="primary" disabled={saving || !(dirty || !view.flag)} onclick={save}>
        {view.flag ? 'Save' : 'Create flag'}
      </button>
      {#if dirty}<span class="unsaved-mark" title="Unsaved changes" aria-label="Unsaved changes">!</span>{/if}
    </span>
  </div>

  {#if pending}
    <div class="alert warn">
      Someone changed this flag on the server.
      <button onclick={() => { draft = null; apply(pending) }}>Load their version</button>
      (drops your changes)
    </div>
  {/if}
  {#if saveErrors.length}
    <div class="alert error">
      <b>Not saved</b>
      <ul>{#each saveErrors as e}<li>{e}</li>{/each}</ul>
    </div>
  {/if}
  {#if view.problems.length}
    <div class="alert warn">
      <b>The saved flag does not fit the feature as the code now publishes it.</b> Apps keep serving the last
      valid version (or the fallback). Fix and save it:
      <ul>{#each view.problems as p}<li>{p}</li>{/each}</ul>
    </div>
  {/if}
  {#if view.removedAt}
    <div class="alert warn">
      <b>Not in the code any more.</b> It was last published {ago(view.publishedAt)}; since
      {new Date(view.removedAt).toLocaleString()} the publication of all the features of {project} (featuresPublish
      --prune) has not had it. Delete it (below) if it is gone for good.
    </div>
  {/if}
  {#if !view.flag}
    <div class="alert info">
      This feature has no flag in {env}: its apps serve its fallback in the code, {#if type === 'json'}<JsonLink value={view.description.variation.fallback} />{:else}<code
        title={formatValue(view.description.variation.fallback)}>{shortValue(view.description.variation.fallback)}</code>{/if}.
      Set it up and create the flag.
    </div>
  {/if}

  <nav class="feature-tabs">
    {#each TABS as t}
      <a href={featureHash(project, env, name, null, t.id)} class:active={tab === t.id}>{t.label}{#if changedTab(t.id)}<span
        class="tab-dot" title="Unsaved changes"></span>{/if}</a>
    {/each}
  </nav>

  <!-- The tabs stay in the page, hidden: the editors keep their state (folded rules, builder or text) -->
  <div hidden={tab !== 'targeting'}>

  {#key generation}

    {#if !draft.on}
      <div class="alert info">
        <b>The flag is off:</b> nothing below applies until you turn it on. Set it up, check it in Try it, then turn
        it on and save. When <b>off</b>, everyone gets
        <VariationTag variations={draft.variations} index={draft.offVariation} {type} />
        <a class="edit-link" href={featureHash(project, env, name, null, 'variations')} title="Change the off variation"
          onclick={() => (offAsked = true)}>✎</a>
      </div>
    {/if}

    <!-- Folded by default: its summary says how many contexts get which variation, as they skip the rules -->
    <details class="card foldable">
      <summary>
        <div>
          <!-- Folded: who gets what, in short, after the count (open, the fields show it); one variation: the count is its own -->
          <h2>Individual targets{#if targetCounts.total > 0}<span class="count-badge" title="Contexts targeted">{targetCounts.total}</span><span
            class="targets-short">{#each targetCounts.by as c}<span class="target-short">{#if targetCounts.by.length > 1}<b>{c.n}</b>{/if}<span class="swatch"
            style="background: {colors[c.i]}"></span>{shortLabel(c.i)}</span>{/each}</span>{/if}</h2>
          <!-- The key attribute when the feature has one (with several, the editor asks which) -->
          <p class="muted">Contexts listed here{#if keys.length === 1}{' '}by <code>{keys[0].kind}.{keys[0].name}</code>{/if}
            get their variation before the rules are checked.</p>
        </div>
      </summary>
      {#key draft.variations.length}
        <TargetsEditor bind:config={draft} {fields} {type} />
      {/key}
    </details>

    <section class="card">
      <div class="card-head">
        <h2>Rules</h2>
        {#if draft.rules.length > 0}
          <button class="link small" onclick={() => (folding = { collapsed: !folding.collapsed, n: folding.n + 1 })}>
            {folding.collapsed ? 'Expand all' : 'Collapse all'}
          </button>
        {/if}
      </div>
      <p class="muted">Checked in order: the first rule that matches decides what is served.</p>
      {#each draft.rules as rule, i (rule._key)}
        <RuleEditor
          bind:rule={draft.rules[i]}
          reach={unreachable[i] ?? null}
          {folding}
          startFolded={foldedAtStart.has(rule._key) && !(focus && focus === rule.id)}
          focused={!!focus && focus === rule.id && focusTick}
          labels={draft.rules.map((r, j) => r.description?.trim() || `Rule ${j + 1}`)}
          index={i}
          count={draft.rules.length}
          {project}
          {env}
          feature={name}
          {fields}
          variations={draft.variations}
          {type}
          {segments}
          onmove={(by) => move(i, by)}
          onremove={() => draft.rules.splice(i, 1)}
          onduplicate={() => duplicate(i)}
          onmoveto={(where) => moveTo(i, where)}
        />
      {/each}
      <div class="add-rule"><button onclick={addRule}>+ Add rule</button></div>
    </section>

    <section class="card" class:focused={focusedDefault}>
      <h2>Default rule</h2>
      <p class="muted">Served when the flag is on and no rule matches.</p>
      <div class="serve-line">
        <span class="label">Serve</span>
        <ServeEditor part="choice" bind:serve={draft.fallthrough} variations={draft.variations} {fields} {type} locked={fallthroughLocked} />
      </div>
      {#if draft.fallthrough.rollout}
        <ServeEditor part="rollout" bind:serve={draft.fallthrough} variations={draft.variations} {fields} {type} locked={fallthroughLocked} footer={fallthroughExperiment} />
      {/if}
      {#snippet fallthroughExperiment()}
        <ExperimentControls rule="fallthrough" serve={draft.fallthrough} variations={draft.variations} {type} label="Default rule" />
      {/snippet}
      {#if !draft.fallthrough.rollout}{@render fallthroughExperiment()}{/if}
    </section>
  {/key}
  </div>

  <div hidden={tab !== 'variations'}>
    {#key generation}
    <section class="card">
      <h2>Variations</h2>
      {#snippet fallbackText()}
        {#if fallback != null}, the fallback is
          <!-- A boolean or an enum by its value; other types by the variation's index (their values may be long) -->
          <span class="variation-name" title="The fallback in the code: served when the flag cannot be evaluated">{#if fallbackAt < 0}{#if type === 'json'}<JsonLink value={fallback} />{:else}<code
             title={formatValue(fallback)}>{shortValue(fallback)}</code>{/if} (no variation has it){:else}<span class="swatch" style="background: {colors[fallbackAt]}"></span>{#if
            type === 'boolean' || type === 'enum'}{shortValue(fallback)}{:else if type === 'json'}#{fallbackAt}&nbsp;<JsonLink value={fallback} />{:else}#{fallbackAt}{/if}{/if}</span>{/if}.
      {/snippet}
      {#if view.description.variation.type === 'boolean'}
        <p class="muted">A boolean flag: it serves <code>false</code> or <code>true</code>{@render fallbackText()}</p>
      {:else if view.description.variation.type === 'enum'}
        <p class="muted">An enum: it serves one of the values the code has{@render fallbackText()}</p>
      {:else}
        <p class="muted">The values this flag can serve, of type <code>{view.description.variation.type}</code>{@render fallbackText()}</p>
      {/if}
      <VariationsEditor bind:config={draft} type={view.description.variation.type}
        values={view.description.variation.values} fallback={view.description.variation.fallback}
        colorsHref={featureHash(project, env, name, null, 'settings')} />
      <!-- What everyone gets while the flag is off, whatever the targeting -->
      <div class="off-variation" class:flash={offFlash}>
        <span class="label">When <b>off</b>, serve</span>
        <span class="colored-select">
          <span class="swatch" style="background: {colors[draft.offVariation]}"></span>
          <select bind:value={draft.offVariation} title={type === 'string' ? formatValue(draft.variations[draft.offVariation]) : 'What the flag serves when it is off'}>
            {#each draft.variations as _, i}<option value={i}>{variationLabel(draft.variations, i, type)}</option>{/each}
          </select>
        </span>
        {#if type === 'json'}<JsonEye value={draft.variations[draft.offVariation]} />{/if}
        <span class="muted small">to everyone, whatever the targeting{#if !draft.on} (the flag is off now){/if}</span>
      </div>
    </section>
    {/key}
  </div>

  {#if tab === 'experiments'}
    <ExperimentList {project} {env} {changes} query={{ feature: name, rule: focus }} embedded />
  {/if}

  {#if tab === 'history'}
    <section class="card">
      <h2>History</h2>
      <p class="muted">Coming: who changed this flag, when and what (each saved version, with its diff), and who
        started or stopped its experiments.</p>
    </section>
  {/if}

  {#if tab === 'context'}
  <section class="card">
    <h2>Context</h2>
    <p class="muted">
      The attributes rules can use, as the code publishes them. A name is unique per kind; use <code>kind.name</code>
      when several kinds have it.
    </p>
    <table class="fields">
      <thead><tr><th>Kind</th><th>Attribute</th><th>Type</th></tr></thead>
      <tbody>
        {#each kinds as kind}
          {#each fields.filter((f) => f.kind === kind) as f}
            <tr>
              <td class="muted">{f.kind}</td>
              <td class="mono">
                {f.name}{#if f.key}<span class="badge key" title="The key attribute: targets and rollouts use it by default">key</span>{/if}
              </td>
              <td><span class="tag">{f.type}</span></td>
            </tr>
          {/each}
        {/each}
      </tbody>
    </table>
    <p class="muted small">Published {new Date(view.publishedAt).toLocaleString()}{view.flag ? ` · flag version ${view.flag.version}, saved ${new Date(view.flag.updatedAt).toLocaleString()}` : ''}</p>
  </section>
  {/if}

  <div hidden={tab !== 'settings'}>
  {#key name}
    <FeatureSettingsCard {project} {env} feature={name} settings={view.settings} onsaved={(v) => (view = { ...view, settings: v.settings })} />
  {/key}

  <section class="card stub">
    <h2>Lifecycle <span class="badge">not implemented yet</span></h2>
    <p class="muted">A placeholder: nothing here is saved or used yet.</p>
    <label class="field">Type
      <select disabled>
        <option>Temporary: a rollout or an experiment, to be removed from the code</option>
        <option>Permanent: a kill switch, a setting, an entitlement</option>
      </select>
    </label>
    <label class="field">Remove by <input type="date" disabled /></label>
    <div class="field">
      Stale
      <span class="muted small">Will say when the flag looks done: one variation served to everyone for weeks, or no evaluations
        lately. Time to remove it from the code (and its fallback with it).</span>
    </div>
  </section>



  <section class="card">
    <h2>Variation colors</h2>
    <p class="muted">How the variations are marked on this page and in its experiments. No two share a color.</p>
    <div class="variation-colors">
      {#each draft.variations as _, i}
        <ColorPicker color={colors[i]} taken={colors.filter((_, j) => j !== i)} onpick={(c) => setVariationColor(draft, i, c)}
          label="Change"><span class="color-name" title={formatValue(draft.variations[i])}>{variationLabel(draft.variations, i, type)}</span></ColorPicker>
      {/each}
    </div>
  </section>

  <section class="card danger">
    <h2>Danger zone</h2>
    <div class="row">
      <button class="danger" disabled={!view.flag} onclick={deleteFlag}>Delete flag</button>
      <button class="danger" onclick={deleteFeature}>Delete feature</button>
    </div>
  </section>
  </div>
</div>

<!-- Hidden when closed, not removed: the context typed in stays for the next time -->
<aside class="try-panel" hidden={!trying}>
    <div class="try-head">
      <h2>Try it</h2>
      <button class="icon" title="Close" onclick={() => (trying = false)}>✕</button>
    </div>
    <p class="muted small">Type a context to see what this flag, as edited here (saved or not), serves for it, and why.</p>
    <PreviewPanel {project} {env} {name} {fields} {type} config={draft} />
  </aside>
{/if}
