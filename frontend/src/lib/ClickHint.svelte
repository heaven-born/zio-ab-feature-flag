<script>
  import { tick } from 'svelte'

  /** A small hint opened by a click on `label` (a dotted link, or a round "?" with `round`): its content (children)
    * in a popup kept inside the dialog it is in (or the window), closed by a click outside, Escape or a scroll. */
  let { label = '?', round = false, children } = $props()

  let shown = $state(false)
  let anchor
  let pop
  let place = $state('')

  const Margin = 8

  async function toggle() {
    shown = !shown
    if (!shown) return
    place = 'visibility: hidden'
    await tick()
    const a = anchor.getBoundingClientRect()
    const box = anchor.closest('dialog')?.getBoundingClientRect() ?? { left: 0, top: 0, right: innerWidth, bottom: innerHeight }
    const p = pop.getBoundingClientRect()
    const left = Math.max(box.left + Margin, Math.min(a.left, box.right - Margin - p.width))
    const below = a.bottom + 4
    const top = below + p.height <= box.bottom - Margin ? below : Math.max(box.top + Margin, a.top - 4 - p.height)
    place = `left: ${left}px; top: ${top}px`
  }

  // Placed against the window: a scroll would leave it behind, so it closes
  $effect(() => {
    if (!shown) return
    const close = () => (shown = false)
    addEventListener('scroll', close, true)
    return () => removeEventListener('scroll', close, true)
  })
</script>

<svelte:window onclick={(e) => shown && !anchor?.contains(e.target) && (shown = false)}
  onkeydown={(e) => { if (shown && e.key === 'Escape') { shown = false; e.preventDefault() } }} />

<span class="hint-anchor" bind:this={anchor}><button type="button" class="hint" class:round aria-expanded={shown}
  aria-label={round ? 'Help' : null} onclick={toggle}>{label}</button>{#if shown}<span class="hint-pop" role="tooltip" bind:this={pop}
  style={place}>{@render children()}</span>{/if}</span>
