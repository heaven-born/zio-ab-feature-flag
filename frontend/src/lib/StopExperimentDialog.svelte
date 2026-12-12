<script>
  import { api } from './api.js'
  import VariationTag from './VariationTag.svelte'

  /** Stops a running experiment: the winner, if one is picked, and whether its rule then serves it. */
  let { project, env, experiment, type, onstopped } = $props()

  let dialog
  let winner = $state('')
  let serveWinner = $state(true)
  let error = $state(null)
  let busy = $state(false)

  const snapshot = $derived(experiment.iterations[experiment.iterations.length - 1].snapshot)
  const served = $derived(snapshot.weights.filter((w) => w.weight > 0).map((w) => w.variation))

  export function open() {
    winner = ''
    serveWinner = true
    error = null
    dialog.showModal()
  }

  async function stop() {
    busy = true
    try {
      const picked = winner === '' ? null : Number(winner)
      const stopped = await api.stopExperiment(project, env, experiment.id, { winner: picked == null ? null : snapshot.keys[picked], serveWinner: picked != null && serveWinner })
      dialog.close()
      onstopped?.(stopped)
    } catch (e) {
      error = e.message
    } finally {
      busy = false
    }
  }
</script>

<dialog bind:this={dialog} class="modal">
  <h2>Stop {experiment.name}</h2>
  <p class="muted">The rule stops splitting its audience for the experiment; its results stay, as they are now.</p>
  <fieldset>
    <legend>Winner</legend>
    <label class="radio"><input type="radio" bind:group={winner} value="" /> No winner</label>
    {#each served as v}
      <label class="radio"><input type="radio" bind:group={winner} value={String(v)} /> <VariationTag variations={snapshot.variations} index={v} {type} /></label>
    {/each}
  </fieldset>
  <label class="check-label" class:disabled={winner === ''}>
    <input type="checkbox" bind:checked={serveWinner} disabled={winner === ''} />
    Serve the winner to the rule's audience (instead of the rollout)
  </label>
  {#if error}<div class="alert error">{error}</div>{/if}
  <div class="modal-actions">
    <button onclick={() => dialog.close()}>Cancel</button>
    <button class="danger" disabled={busy} onclick={stop}>Stop experiment</button>
  </div>
</dialog>
