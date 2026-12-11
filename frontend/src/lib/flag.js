/** Helpers for flag configs (the JSON the backend checks and stores) and feature descriptions. */

export const TOTAL_WEIGHT = 100000

export const clone = (value) => JSON.parse(JSON.stringify(value))

/** A new flag for a feature: off, serving the feature's fallback. A boolean one serves true when on and false
  * when off. */
export function newFlag(description) {
  const { type, fallback, values = [] } = description.variation
  const variations = type === 'boolean' ? [...BOOLEAN_VARIATIONS] : type === 'enum' ? [...values] : [fallback]
  const index = Math.max(0, variations.findIndex((v) => JSON.stringify(v) === JSON.stringify(fallback)))
  const boolean = type === 'boolean'
  return {
    feature: description.feature,
    on: false,
    variations,
    rules: [],
    fallthrough: { variation: boolean ? 1 : index },
    offVariation: boolean ? 0 : index
  }
}

export function formatValue(value) {
  return typeof value === 'string' ? value : JSON.stringify(value)
}

/** A boolean flag has exactly two variations, false and true, in this order: the UI shows no variation editor
  * for it, and labels its variations by value alone. */
export const BOOLEAN_VARIATIONS = [false, true]

export const isStandardBoolean = (variations) =>
  variations.length === 2 && variations[0] === false && variations[1] === true

/** Turns a boolean flag with other variations (made outside the UI, say [true] or [true, false]) into [false, true],
  * keeping what every rule, target and rollout serves. Variations that are not booleans serve false. */
export function toStandardBoolean(config) {
  remapVariations(config, [...BOOLEAN_VARIATIONS], (value) => (value === true ? 1 : 0))
}

/** An enum flag offers exactly the enum's values (the names of its cases, as the code publishes them), in order. */
export const isEnumList = (variations, values) =>
  variations.length === values.length && variations.every((v, i) => v === values[i])

/** Turns an enum flag into one with exactly the enum's values, keeping what every rule, target and rollout serves.
  * Values the enum no longer has serve its fallback. */
export function toEnumValues(config, values, fallback) {
  const fallbackIndex = Math.max(0, values.indexOf(fallback))
  remapVariations(config, [...values], (value) => (values.includes(value) ? values.indexOf(value) : fallbackIndex))
}

/** Replaces the variations of a flag; `indexOf(old value)` is the new index of what served it. */
function remapVariations(config, variations, indexOf) {
  const index = (i) => indexOf(config.variations[i])
  for (const s of [...config.rules, config.fallthrough]) {
    if (s.variation !== undefined) s.variation = index(s.variation)
    if (s.rollout) {
      const weights = variations.map(() => 0)
      for (const w of s.rollout.weights) weights[index(w.variation)] += w.weight
      s.rollout.weights = weights.map((weight, variation) => ({ variation, weight }))
      if (s.rollout.control !== undefined) s.rollout.control = index(s.rollout.control)
    }
  }
  config.offVariation = index(config.offVariation)
  const targets = variations.map(() => [])
  for (const t of config.targets ?? []) targets[index(t.variation)].push(...t.values)
  const attribute = config.targets?.[0]?.attribute
  config.targets = targets
    .map((values, variation) => ({ variation, values, ...(attribute ? { attribute } : {}) }))
    .filter((t) => t.values.length > 0)
  config.variations = variations
}

/** How a variation is shown: by its value, with its number when values may repeat (types other than boolean and
  * enum, whose values are unique). */
export function variationLabel(variations, index, type) {
  if (index >= variations.length) return `#${index} (missing)`
  if (isStandardBoolean(variations) || type === 'boolean' || type === 'enum') return formatValue(variations[index])
  return `#${index} ${formatValue(variations[index])}`
}

/** Where a variation is used: rules, the fallthrough, the off variation, rollout weights, targets. */
function serves(config) {
  return [...config.rules, config.fallthrough]
}

export function isReferenced(config, index) {
  if (config.offVariation === index) return true
  if ((config.targets ?? []).some((t) => t.variation === index && t.values.length > 0)) return true
  return serves(config).some(
    (s) => s.variation === index || (s.rollout?.weights ?? []).some((w) => w.variation === index && w.weight > 0)
  )
}

/** Removes an unreferenced variation and shifts the indices after it. */
export function removeVariation(config, index) {
  const shift = (i) => (i > index ? i - 1 : i)
  config.variations.splice(index, 1)
  config.offVariation = shift(config.offVariation)
  config.targets = (config.targets ?? []).filter((t) => t.variation !== index).map((t) => ({ ...t, variation: shift(t.variation) }))
  for (const s of serves(config)) {
    if (s.variation !== undefined) s.variation = shift(s.variation)
    if (s.rollout) {
      s.rollout.weights = s.rollout.weights.filter((w) => w.variation !== index).map((w) => ({ ...w, variation: shift(w.variation) }))
      if (s.rollout.control === index) delete s.rollout.control
      else if (s.rollout.control !== undefined) s.rollout.control = shift(s.rollout.control)
    }
  }
}

/** Fields a rollout can bucket by, and the default one (the single key attribute). */
export function bucketFields(fields) {
  return fields.filter((f) => f.type === 'string' || f.type === 'int')
}

export const keyFields = (fields) => fields.filter((f) => f.key && (f.type === 'string' || f.type === 'int'))

/** "3 minutes ago" */
export function ago(iso) {
  const seconds = Math.max(0, (Date.now() - new Date(iso).getTime()) / 1000)
  const units = [[86400, 'day'], [3600, 'hour'], [60, 'minute']]
  for (const [size, unit] of units) {
    const n = Math.floor(seconds / size)
    if (n >= 1) return `${n} ${unit}${n > 1 ? 's' : ''} ago`
  }
  return 'just now'
}

export function keyField(fields) {
  const keys = fields.filter((f) => f.key)
  return keys.length === 1 ? keys[0] : null
}

/** A field's name in rules: bare when no other kind has it, else kind.name (as the server resolves it). */
export function fieldRef(fields, field) {
  return fields.filter((f) => f.name === field.name).length === 1 ? field.name : `${field.kind}.${field.name}`
}

export function resolveField(fields, ref) {
  const [a, b] = ref.split('.')
  if (b !== undefined) return fields.find((f) => f.kind === a && f.name === b)
  const matching = fields.filter((f) => f.name === a)
  return matching.length === 1 ? matching[0] : undefined
}

export function stripEmpty(config) {
  const copy = clone(config)
  for (const rule of copy.rules) {
    delete rule._key
    if (!rule.description?.trim()) delete rule.description
  }
  copy.targets = (copy.targets ?? []).filter((t) => t.values.length > 0)
  for (const t of copy.targets) if (!t.attribute) delete t.attribute
  if (copy.targets.length === 0) delete copy.targets
  for (const s of [...copy.rules, copy.fallthrough]) {
    if (s.rollout) {
      delete s.variation
      if (s.rollout.seed === null || s.rollout.seed === '') delete s.rollout.seed
      if (!s.rollout.bucketBy) delete s.rollout.bucketBy
    } else delete s.rollout
  }
  return copy
}

/** The running experiments of the saved flag that saving the draft restarts or ends, as the server decides
  * (FlagConfig.withExperimentStarts): an experiment restarts when its weights, bucketing field, seed or rule condition
  * change, and ends when its rule is deleted or its rollout is no longer an experiment. [{ name, what, reasons }] */
export function experimentChanges(saved, draft) {
  if (!saved) return []
  const same = (a, b) => JSON.stringify(a ?? null) === JSON.stringify(b ?? null)
  const weights = (r) => r.weights.map((w) => ({ variation: w.variation, weight: w.weight }))
  const running = [
    ...saved.rules.filter((r) => r.id && r.rollout?.experiment).map((r) => ({ rule: r, rollout: r.rollout })),
    ...(saved.fallthrough.rollout?.experiment ? [{ rule: null, rollout: saved.fallthrough.rollout }] : [])
  ]
  return running.flatMap(({ rule, rollout }) => {
    const index = rule ? draft.rules.findIndex((r) => r.id === rule.id) : -1
    const name = rule ? (index >= 0 ? `Rule ${index + 1}` : 'A deleted rule') : 'Default rule'
    if (rule && index < 0) return [{ name, what: 'ends', reasons: ['its rule is deleted'] }]
    const now = rule ? draft.rules[index].rollout : draft.fallthrough.rollout
    if (!now?.experiment) return [{ name, what: 'ends', reasons: [now ? 'no longer an experiment' : 'no longer a rollout'] }]
    const reasons = [
      !same(weights(rollout), weights(now)) && 'weights',
      !same(rollout.bucketBy || null, now.bucketBy || null) && 'Bucket by',
      !same(rollout.seed ?? null, now.seed === '' ? null : now.seed ?? null) && 'seed',
      rule && rule.rule !== draft.rules[index].rule && 'condition'
    ].filter(Boolean)
    return reasons.length ? [{ name, what: 'restarts', reasons }] : []
  })
}
