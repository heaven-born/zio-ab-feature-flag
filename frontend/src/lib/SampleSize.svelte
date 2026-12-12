<script>
  /** Is there enough data? For the primary metric's results: the smallest lift the units so far would show, and how
    * many units it takes to show a lift one picks (and, while it runs, how long at its pace). Two-sided test at
    * p < 0.05 with 80% power, the control's variance taken for every variation. `startedAt`, `stoppedAt`: of the
    * iteration (ms). */
  let { results, startedAt, stoppedAt = null } = $props()

  const Z = 1.96 + 0.8416 // p < 0.05 two-sided, 80% power
  const LIFTS = [0.01, 0.02, 0.05, 0.1, 0.2]
  let target = $state(0.05)

  const pct = (x) => `${(x * 100).toFixed(x < 0.1 ? 1 : 0)}%`
  const count = (n) => Math.ceil(n).toLocaleString()

  const estimate = $derived.by(() => {
    const group = results?.results.find((g) => g.sameUnit)
    if (!group || group.units === 0) return null
    const control = group.variations.find((v) => v.control)
    const arms = group.variations.filter((v) => !v.control)
    if (!control || control.units === 0 || arms.length === 0) return { note: 'The control has no units yet.' }
    if (control.mean === 0)
      return { note: results.metric.value === 'conversion' ? 'No conversions in the control yet: too early to estimate.' : 'The control has no values yet: too early to estimate.' }
    // No spread yet (every unit converted, or the same value everywhere), or a server that does not send it
    if (!(control.variance > 0)) return { note: 'Too little data to estimate yet.' }
    const smallest = Math.min(control.units, ...arms.map((v) => v.units))
    const detectable = smallest > 0 ? (Z * Math.sqrt(control.variance / control.units + control.variance / Math.max(1, Math.min(...arms.map((v) => v.units))))) / control.mean : null
    // Units each variation needs to show the target lift (equal variations)
    const needed = (Z * Z * 2 * control.variance) / (target * control.mean) ** 2
    const progress = Math.min(1, smallest / needed)
    // The pace: the smallest variation's units per day so far
    const end = stoppedAt ?? Date.now()
    const days = (end - startedAt) / 86400000
    const perDay = days >= 1 / 24 ? smallest / days : null
    const daysLeft = !stoppedAt && perDay && progress < 1 ? (needed - smallest) / perDay : null
    return { smallest, detectable, needed, progress, daysLeft }
  })

  const daysText = (d) => (d < 1 ? 'less than a day' : d < 1.5 ? 'about a day' : `about ${Math.round(d)} days`)
</script>

{#if estimate}
  <div class="sample-size">
    <b>Enough data?</b>
    {#if estimate.note}
      <span class="muted">{estimate.note}</span>
    {:else}
      {#if estimate.detectable != null}
        With {estimate.smallest.toLocaleString()} units in the smallest variation, a lift of ±{pct(estimate.detectable)} or more would show.
      {/if}
      <div class="sample-target">
        To show a
        <select bind:value={target} aria-label="Lift to show">{#each LIFTS as l}<option value={l}>{Math.round(l * 100)}%</option>{/each}</select>
        lift: ~{count(estimate.needed)} units per variation
        <span class="sample-bar" title="{pct(estimate.progress)} of them"><span style="width: {estimate.progress * 100}%"></span></span>
        {#if estimate.progress >= 1}<span class="ok">enough</span>
        {:else}<span class="muted">{pct(estimate.progress)}{#if estimate.daysLeft != null}, {daysText(estimate.daysLeft)} more at the current pace{/if}</span>{/if}
      </div>
      <p class="muted small">80% chance to see a lift that size at p &lt; 0.05. Stopping early, as soon as a result looks significant, finds false winners: wait for the units.</p>
    {/if}
  </div>
{/if}
