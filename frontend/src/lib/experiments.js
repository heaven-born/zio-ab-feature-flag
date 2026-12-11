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

/** The running experiment of a rule (its id, or 'fallthrough'), and how many it has had. */
export function ofRule(experiments, rule) {
  const all = experiments.filter((x) => x.rule === rule)
  return { running: all.find((x) => x.status === 'running') ?? null, count: all.length, stopped: all.filter((x) => x.status !== 'running') }
}
