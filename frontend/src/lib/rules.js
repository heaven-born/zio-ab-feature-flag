/** The rule builder: a rule made of conditions joined by `and`, to and from rule text (the language of the backend:
  * `age >= 18 and country in ["DE", "AT"]`, `tags contains "vip"`, `version(appVersion) >= "2.1"`, `segment "beta"`).
  * Rules the builder cannot show (or, parentheses...) are edited as text. */
import { fieldRef, resolveField } from './flag.js'

/** The pseudo-field of a `segment "name"` condition. */
export const SEGMENT = '@segment'

const comparisons = ['=', '!=', '>', '>=', '<', '<=']
const versions = ['version =', 'version !=', 'version >', 'version >=', 'version <', 'version <=']
const stringOps = ['contains', 'startsWith', 'endsWith', 'matches']

export const isList = (type) => type.startsWith('list[') && type.endsWith(']')
export const elementOf = (type) => type.slice(5, -1)

/** The operators of a field type, in the builder. */
export function operatorsOf(type) {
  if (type === 'string') return ['=', '!=', 'in', ...stringOps, ...versions]
  if (type === 'int' || type === 'double') return [...comparisons, 'in']
  if (type === 'date') return comparisons
  if (isList(type)) return ['contains']
  return []
}

export const OPERATOR_LABELS = {
  in: 'is one of',
  contains: 'contains',
  startsWith: 'starts with',
  endsWith: 'ends with',
  matches: 'matches regex',
  'version =': 'version =',
  'version !=': 'version ≠',
  'version >': 'version >',
  'version >=': 'version ≥',
  'version <': 'version <',
  'version <=': 'version ≤'
}

export const usable = (field) => operatorsOf(field.type).length > 0

/** The type of the value a condition compares with. */
export function valueType(field, op) {
  if (op.startsWith('version') || op === 'startsWith' || op === 'endsWith' || op === 'matches') return 'string'
  if (op === 'contains') return isList(field.type) ? elementOf(field.type) : 'string'
  return field.type
}

function literal(type, text) {
  const value = text.trim()
  return type === 'string' || type === 'date' ? JSON.stringify(value) : value
}

/** The text of a condition; empty while it is incomplete. */
export function conditionText(fields, condition) {
  if (condition.field === SEGMENT) return condition.value ? `segment ${JSON.stringify(condition.value)}` : ''
  const field = resolveField(fields, condition.field)
  if (!field) return ''
  const name = fieldRef(fields, field)
  const type = valueType(field, condition.op)
  if (type !== 'string' && condition.value.trim() === '') return ''
  if (condition.op === 'in') {
    const values = condition.value.split(',').map((v) => v.trim()).filter((v) => v !== '')
    if (values.length === 0) return ''
    return `${name} in [${values.map((v) => literal(type, v)).join(', ')}]`
  }
  if (condition.op.startsWith('version ')) {
    if (condition.value.trim() === '') return ''
    return `version(${name}) ${condition.op.slice(8)} ${JSON.stringify(condition.value.trim())}`
  }
  return `${name} ${condition.op} ${literal(type, condition.value)}`
}

export function rulesText(fields, conditions) {
  return conditions.map((c) => conditionText(fields, c)).filter((t) => t !== '').join(' and ')
}

/** Splits text on a separator outside string literals. */
function splitOutsideStrings(text, separator) {
  const parts = []
  let current = ''
  let inString = false
  for (let i = 0; i < text.length; i++) {
    const c = text[i]
    if (c === '"' && text[i - 1] !== '\\') inString = !inString
    if (!inString && text.startsWith(separator, i)) {
      parts.push(current)
      current = ''
      i += separator.length - 1
    } else current += c
  }
  parts.push(current)
  return parts
}

function parseValue(type, text) {
  const value = text.trim()
  if (type === 'string' || type === 'date') {
    if (!/^".*"$/.test(value)) return null
    try { return JSON.parse(value) } catch { return null }
  }
  return /^-?\d+(\.\d+)?$/.test(value) ? value : null
}

const NAME = '([A-Za-z_][\\w.]*)'

/** The conditions of a rule, or null when the builder cannot show it. */
export function parseConditions(fields, text) {
  if (text.trim() === '') return []
  if (/[()]/.test(text.replace(/"(?:[^"\\]|\\.)*"/g, '""').replace(/version\s*\(\s*[\w.]+\s*\)/g, 'v'))) return null
  const conditions = []
  for (const part of splitOutsideStrings(text, ' and ')) {
    if (splitOutsideStrings(part, ' or ').length > 1) return null
    const condition = parseCondition(fields, part.trim())
    if (!condition) return null
    conditions.push(condition)
  }
  return conditions
}

function parseCondition(fields, part) {
  let m = part.match(/^segment\s+(".*")$/i)
  if (m) {
    const name = parseValue('string', m[1])
    return name === null ? null : { field: SEGMENT, op: 'in segment', value: name }
  }
  const fieldOf = (ref) => {
    const field = resolveField(fields, ref)
    return field && usable(field) ? field : null
  }
  const qualified = (field) => `${field.kind}.${field.name}`

  m = part.match(new RegExp(`^version\\s*\\(\\s*${NAME}\\s*\\)\\s*(>=|<=|!=|=|>|<)\\s*(".*")$`, 'i'))
  if (m) {
    const field = fieldOf(m[1])
    const value = parseValue('string', m[3])
    return field && field.type === 'string' && value !== null ? { field: qualified(field), op: `version ${m[2]}`, value } : null
  }
  m = part.match(new RegExp(`^${NAME}\\s+(contains|startsWith|endsWith|matches)\\s+(.+)$`, 'i'))
  if (m) {
    const field = fieldOf(m[1])
    if (!field) return null
    const op = stringOps.find((o) => o.toLowerCase() === m[2].toLowerCase())
    if (!operatorsOf(field.type).includes(op)) return null
    const value = parseValue(valueType(field, op), m[3])
    return value === null ? null : { field: qualified(field), op, value }
  }
  m = part.match(new RegExp(`^${NAME}\\s+in\\s*\\[(.*)\\]$`, 'i'))
  if (m) {
    const field = fieldOf(m[1])
    if (!field || !operatorsOf(field.type).includes('in')) return null
    const values = splitOutsideStrings(m[2], ',').filter((v) => v.trim() !== '').map((v) => parseValue(field.type, v))
    return values.some((v) => v === null) ? null : { field: qualified(field), op: 'in', value: values.join(', ') }
  }
  m = part.match(new RegExp(`^${NAME}\\s*(>=|<=|!=|=|>|<)\\s*(.+)$`))
  if (m) {
    const field = fieldOf(m[1])
    if (!field || !operatorsOf(field.type).includes(m[2])) return null
    const value = parseValue(field.type, m[3])
    return value === null ? null : { field: qualified(field), op: m[2], value }
  }
  return null
}
