/** The flag editor's modes, from the simplest. Each one edits a subset of the configs the next one edits, so a
  * flag set up in a simpler mode is unchanged in a richer one.
  *
  * Basic edits flags of one shape: no individual targets, no percentage rollout, and either
  *  - no rule: the default rule serves everyone one variation (the "treatment"), or
  *  - one rule (the audience) with the treatment, and the default rule serves everyone else one variation.
  * For a boolean flag the treatment is true, with false for everyone else and when off.
  * Advanced: anything. */

import { TOTAL_WEIGHT, clone, variationLabel } from './flag.js'

export const MODES = [
  { id: 'basic', label: 'Basic', hint: 'Turn the feature on for everyone, or for the contexts that match a condition.' },
  { id: 'advanced', label: 'Advanced', hint: 'Individual targets, any number of rules, rollouts anywhere.' }
]

const rank = (mode) => MODES.findIndex((m) => m.id === mode)

const hasTargets = (config) => (config.targets ?? []).some((t) => t.values.length > 0)

/** What the flag serves the contexts it is about: the audience's rule, or the default rule. */
export const treatment = (config) => config.rules[0] ?? config.fallthrough

export function fits(config, mode, type) {
  if (mode === 'advanced') return true
  if (hasTargets(config) || config.rules.length > 1) return false
  if (config.rules.length === 1 && config.fallthrough.rollout) return false
  const t = treatment(config)
  if (t.rollout) return false
  return type !== 'boolean' ||
    (t.variation === 1 && config.offVariation === 0 && (config.rules.length === 0 || config.fallthrough.variation === 0))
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
  if (c.rules.length === 1 && c.fallthrough.rollout) {
    dropped.push(`the percentage rollout of the default rule: contexts that do not match rule 1 will get ${variationLabel(c.variations, c.offVariation, type)}`)
    c.fallthrough = { variation: c.offVariation }
  }

  const t = treatment(c)
  if (t.rollout) {
    // The variation with the largest share; for a boolean flag, true: Basic serves true to its audience
    const top = type === 'boolean' ? { variation: 1 }
      : t.rollout.weights.reduce((a, b) => (b.weight > a.weight ? b : a), { variation: 0, weight: -1 })
    const share = t.rollout.weights.map((w) => `${w.weight / (TOTAL_WEIGHT / 100)}% ${variationLabel(c.variations, w.variation, type)}`)
    dropped.push(`the percentage rollout (${share.join(', ')}): ${variationLabel(c.variations, top.variation, type)} for all of them`)
    delete t.rollout
    t.variation = top.variation
  }
  const others = c.rules.length === 1 ? c.fallthrough.variation : 0
  if (type === 'boolean' && (t.variation !== 1 || c.offVariation !== 0 || others !== 0)) {
    const was = [`${variationLabel(c.variations, t.variation, type)} to ${c.rules.length ? 'the contexts that match' : 'everyone'}`]
    if (c.rules.length) was.push(`${variationLabel(c.variations, others, type)} to everyone else`)
    was.push(`${variationLabel(c.variations, c.offVariation, type)} when off`)
    dropped.push(`serving ${was.join(', ')}: it will be true to ${c.rules.length ? 'them' : 'everyone'}, false otherwise`)
    t.variation = 1
    c.offVariation = 0
    if (c.rules.length === 1) c.fallthrough = { variation: 0 }
  }
  return { config: c, dropped }
}
