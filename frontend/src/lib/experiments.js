import { TOTAL_WEIGHT, variationLabel } from './flag.js'

/** How people see the rule an iteration tested: its name, else "Rule 2" or "Default rule". */
export function ruleLabel(snapshot) {
  if (snapshot.description) return snapshot.description
  return snapshot.ruleIndex == null ? 'Default rule' : `Rule ${snapshot.ruleIndex + 1}`
}

/** What an iteration tested, in a line: list 50% / grid 50%. */
export function splitLabel(snapshot, type) {
  return snapshot.weights
    .filter((w) => w.weight > 0)
    .map((w) => `${variationLabel(snapshot.variations, w.variation, type)} ${w.weight / (TOTAL_WEIGHT / 100)}%`)
    .join(' / ')
}

export const date = (ms) => (ms == null ? '' : new Date(ms).toLocaleString())

export const shortDate = (ms) =>
  ms == null ? '' : new Date(ms).toLocaleDateString(undefined, { day: 'numeric', month: 'short', year: 'numeric' })

/** A date with its time, to the minute: Dec 12, 2026, 14:05. */
export const shortDateTime = (ms) =>
  ms == null ? '' : new Date(ms).toLocaleString(undefined, { day: 'numeric', month: 'short', year: 'numeric', hour: '2-digit', minute: '2-digit' })

/** The running experiment of a rule (its id, or 'fallthrough'), and how many it has had. */
export function ofRule(experiments, rule) {
  const all = experiments.filter((x) => x.rule === rule)
  return { running: all.find((x) => x.status === 'running') ?? null, count: all.length, stopped: all.filter((x) => x.status !== 'running') }
}

/** What starting an experiment on a rule (its id, or 'fallthrough') of a saved flag would test, as a snapshot is:
  * null when the rule serves no rollout. */
export function snapshotOf(config, rule) {
  if (!config) return null
  const index = rule === 'fallthrough' ? -1 : config.rules.findIndex((r) => r.id === rule)
  if (rule !== 'fallthrough' && index < 0) return null
  const serve = index < 0 ? config.fallthrough : config.rules[index]
  if (!serve.rollout) return null
  const served = serve.rollout.weights.filter((w) => w.weight > 0).map((w) => w.variation)
  return {
    rule,
    ruleIndex: index < 0 ? null : index,
    description: index < 0 ? null : config.rules[index].description?.trim() || null,
    condition: index < 0 ? null : config.rules[index].rule,
    variations: config.variations,
    keys: config.keys,
    colors: config.colors,
    weights: serve.rollout.weights,
    control: serve.rollout.control ?? served[0] ?? 0,
    bucketBy: serve.rollout.bucketBy ?? null,
    seed: serve.rollout.seed ?? null
  }
}

const split = (s, type) => splitLabel(s, type) || '—'
const sameWeights = (a, b) => split(a, null) === split(b, null)

/** How `next` differs from `before` (snapshots): [{ what, from, to, assigns }], `assigns` when it changes who gets
  * which variation (the condition, the weights, the unit, the seed), not only how it is read (the control, the name).
  * `key`: what an empty Bucket by means. */
export function differences(before, next, type, key = 'the key') {
  if (!before || !next) return []
  const out = []
  const label = (s, v) => variationLabel(s.variations, v, type)
  if ((before.condition ?? '') !== (next.condition ?? ''))
    out.push({ what: 'condition', from: before.condition ?? '—', to: next.condition ?? '—', assigns: true })
  if (!sameWeights(before, next)) out.push({ what: 'weights', from: split(before, type), to: split(next, type), assigns: true })
  if ((before.bucketBy ?? null) !== (next.bucketBy ?? null))
    out.push({ what: 'Bucket by', from: before.bucketBy ?? key, to: next.bucketBy ?? key, assigns: true })
  if ((before.seed ?? null) !== (next.seed ?? null)) out.push({ what: 'reshuffled', from: before.seed, to: next.seed, assigns: true })
  if (before.control !== next.control) out.push({ what: 'control', from: label(before, before.control), to: label(next, next.control), assigns: false })
  if ((before.description ?? null) !== (next.description ?? null))
    out.push({ what: 'rule name', from: before.description ?? '—', to: next.description ?? '—', assigns: false })
  return out
}

/** A difference in words: "weights list 50% / grid 50% → list 30% / grid 70%"; "reshuffled" alone. */
export const changeText = (d) => (d.what === 'reshuffled' ? 'units reshuffled' : `${d.what} ${d.from} → ${d.to}`)

/** An action: the element shows its whole text in a tooltip, when its text is clipped (an ellipsis), only then. */
export function titleIfClipped(node) {
  const check = () => {
    if (node.scrollWidth > node.clientWidth) node.title = node.textContent.trim()
    else node.removeAttribute('title')
  }
  node.addEventListener('mouseenter', check)
  return { destroy: () => node.removeEventListener('mouseenter', check) }
}

/** Who the default rule of an iteration splits: everyone the targets and rules above did not take, as they were at
  * its start; null for a rule with a condition, or when what was above was not recorded. */
export function defaultAudience(snapshot) {
  if (snapshot.condition || !snapshot.above) return null
  const taken = [...(snapshot.above.targets.length ? ['targets'] : []), ...snapshot.above.rules.map((r) => r.condition)]
  return taken.length ? `everyone except: ${taken.join(', ')}` : 'everyone'
}
