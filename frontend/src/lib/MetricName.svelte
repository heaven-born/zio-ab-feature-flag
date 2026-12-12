<script>
  /** A metric's name, with a blue globe before it for a global one: one piece, never wrapped. */
  let { name, global = false } = $props()
</script>

<span class="metric-name" title={global ? 'A global metric of the organization' : null}>
  {#if global}<svg class="globe" viewBox="0 0 16 16" width="14" height="14" aria-label="global"><circle cx="8" cy="8" r="6.5" fill="none" stroke="currentColor" stroke-width="1.4"/><ellipse cx="8" cy="8" rx="2.8" ry="6.5" fill="none" stroke="currentColor" stroke-width="1.2"/><path d="M1.8 6h12.4M1.8 10h12.4" stroke="currentColor" stroke-width="1.2"/></svg>{/if}{name}
</span>
