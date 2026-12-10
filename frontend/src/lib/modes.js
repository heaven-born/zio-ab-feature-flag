/** The flag editor's modes, from the simplest. Each one edits a subset of the configs the next one edits, so a
  * flag set up in a simpler mode is unchanged in a richer one.
  *
  * Basic and A/B edit flags of one shape: no individual targets, and either
  *  - no rule: the default rule serves everyone (the "treatment"), or
  *  - one rule (the audience) with the treatment, and everyone else gets what the flag serves when off.
  * Basic: the treatment is one variation; for a boolean flag, true, with false for everyone else.
  * A/B: the treatment may be a percentage rollout.
  * Advanced: anything. */

import { TOTAL_WEIGHT, clone, variationLabel } from './flag.js'

export const MODES = [
  { id: 'basic', label: 'Basic', hint: 'Turn the feature on for everyone, or for the contexts that match a condition.' },
  { id: 'ab', label: 'A/B test', hint: 'Split everyone, or the contexts that match a condition, between the variations by percentage.' },
  { id: 'advanced', label: 'Advanced', hint: 'Individual targets, any number of rules, rollouts anywhere.' }
]

const rank = (mode) => MODES.findIndex((m) => m.id === mode)

const hasTargets = (config) => (config.targets ?? []).some((t) => t.values.length > 0)

/** What the flag serves the contexts it is about: the audience's rule, or the default rule. */
export const treatment = (config) => config.rules[0] ?? config.fallthrough

export function fits(config, mode, type) {
  if (mode === 'advanced') return true
  if (hasTargets(config) || config.rules.length > 1) return false
  if (config.rules.length === 1 && config.fallthrough.variation !== config.offVariation) return false
  if (mode === 'ab') return true
  const t = treatment(config)
  if (t.rollout) return false
  return type !== 'boolean' || (t.variation === 1 && config.offVariation === 0)
}

/** The simplest mode that shows the flag as it is. */
export const simplest = (config, type) => MODES.find((m) => fits(config, m.id, type)).id

export const simpler = (mode, than) => rank(mode) < rank(than)

/** The flag cut down to a simpler mode, with what that drops (in words), if anything. */
export function reduce(config, mode, type) {
  const c = clone(config)
  const dropped = []
  if (mode === 'advanced') return { config: c, dropped }

  const keys = (c.targets ?? []).reduce((n, t) => n + t.values.length, 0)
  if (keys > 0) dropped.push(`the individual targets (${keys} ${keys === 1 ? 'key' : 'keys'})`)
  c.targets = []
  if (c.rules.length > 1) {
    dropped.push(c.rules.length === 2 ? 'rule 2' : `rules 2–${c.rules.length}`)
    c.rules = c.rules.slice(0, 1)
  }
  if (c.rules.length === 1 && c.fallthrough.variation !== c.offVariation) {
    dropped.push(`the default rule: contexts that do not match rule 1 will get ${variationLabel(c.variations, c.offVariation)}, as when the flag is off`)
    c.fallthrough = { variation: c.offVariation }
  }
  if (mode === 'ab') return { config: c, dropped }

  const t = treatment(c)
  if (t.rollout) {
    // The variation with the largest share; for a boolean flag, true: Basic serves true to its audience
    const top = type === 'boolean' ? { variation: 1 }
      : t.rollout.weights.reduce((a, b) => (b.weight > a.weight ? b : a), { variation: 0, weight: -1 })
    const share = t.rollout.weights.map((w) => `${w.weight / (TOTAL_WEIGHT / 100)}% ${variationLabel(c.variations, w.variation)}`)
    dropped.push(`the percentage rollout (${share.join(', ')}): ${variationLabel(c.variations, top.variation)} for all of them`)
    delete t.rollout
    t.variation = top.variation
  }
  if (type === 'boolean' && (t.variation !== 1 || c.offVariation !== 0)) {
    dropped.push(`serving ${variationLabel(c.variations, t.variation)} when on and ${variationLabel(c.variations, c.offVariation)} otherwise: it will be true when on, false otherwise`)
    t.variation = 1
    c.offVariation = 0
    if (c.rules.length === 1) c.fallthrough = { variation: 0 }
  }
  return { config: c, dropped }
}
