/** Helpers for flag configs (the JSON the backend checks and stores) and feature descriptions. */

export const TOTAL_WEIGHT = 100000

/** The colors a variation can have: its mark in the variations, the share bar, next to its share... */
export const PALETTE = ['#4c6ef5', '#12b886', '#fab005', '#fa5252', '#7950f2', '#15aabf', '#fd7e14', '#82c91e',
  '#e64980', '#868e96', '#20c997', '#be4bdb']
/** The color of a variation by its index alone (where the flag is not at hand). */
export const variationColor = (i) => PALETTE[i % PALETTE.length]

/** The color of each variation of a flag: the one picked (config.colors, by index), else the next of the palette
  * that no other variation has (true is green, false red). No two variations get one color. */
export function variationColors(config) {
  const n = config.variations.length
  const colors = new Array(n).fill(null)
  const taken = new Set()
  for (let i = 0; i < n; i++) {
    const c = config.colors?.[i]?.toLowerCase()
    if (c && /^#[0-9a-f]{6}$/.test(c) && !taken.has(c)) { colors[i] = c; taken.add(c) }
  }
  for (let i = 0; i < n; i++) {
    if (colors[i]) continue
    // A boolean's own colors: true green, false red
    const value = config.variations[i]
    const own = value === true ? '#12b886' : value === false ? '#fa5252' : PALETTE[i % PALETTE.length]
    const c = !taken.has(own) ? own : PALETTE.find((p) => !taken.has(p)) ?? `hsl(${(i * 47) % 360} 60% 55%)`
    colors[i] = c
    taken.add(c)
  }
  return colors
}

/** Picks the color of variation `index` (one of the palette no other variation has). */
export function setVariationColor(config, index, color) {
  const colors = [...(config.colors ?? [])]
  while (colors.length < config.variations.length) colors.push('')
  colors[index] = color
  config.colors = colors
}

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
  delete config.colors // new variations: the palette's colors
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
  if (config.colors) config.colors.splice(index, 1)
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
  if (copy.colors) {
    while (copy.colors.length && !copy.colors[copy.colors.length - 1]) copy.colors.pop()
    if (copy.colors.length === 0) delete copy.colors
  }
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

