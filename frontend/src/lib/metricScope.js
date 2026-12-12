// Which events of a metric count in an experiment: a local metric's, only those of its project; a global metric's,
// those of its source projects (an explicit list, kept in Organization → Global metrics).

export const isGlobal = (m) => m?.scope === 'global'

/** A short tag: "global" or "local". */
export const scopeTag = (m) => (isGlobal(m) ? 'global' : 'local')

/** What counts, said in full, for an experiment of `project` in `env`. With where the metric was published, also
  * warns when nothing will count. */
/** Whether none of the projects whose events count publishes the metric in `env` (known only with `published`). */
export function silentIn(m, env) {
  if (!m?.published) return false
  const published = new Set(m.published.filter((p) => p.environment === env).map((p) => p.project))
  return !(m.sources ?? []).some((p) => published.has(p))
}

export function scopeNote(m, project, env) {
  if (!m) return ''
  const sources = m.sources ?? []
  const silent = silentIn(m, env)
  if (isGlobal(m)) {
    if (sources.length === 0) return `Global metric with no sources yet: no events count.`
    return `Global metric: counted from the events its sources (${sources.join(', ')}) send in ${env}.` +
      (silent ? ` None of them publishes it in ${env} yet: no events will count.` : '')
  }
  return `Local to ${project}: counted from ${project}'s events only.` +
    (silent ? ` ${project} does not publish it in ${env}: no events will count.` : '')
}

/** The label of a metric in a native picker (an <option> holds text only: the globe as an emoji):
  * "🌐 Revenue (customer, double)" for a global one, "FilterUsed (customer, conversion)" for a local one. */
export const metricLabel = (m) => `${isGlobal(m) ? '🌐 ' : ''}${m.metric} (${m.unitKind}, ${m.value})`

export const VALUE_TYPES = { conversion: 'conversion', int: 'count (int)', double: 'value (double)' }
