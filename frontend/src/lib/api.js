import { experimentFromWire, fromWire, resultsFromWire, toWire } from './flag.js'

/** The backend's API (proxied by Vite under /api). Failures throw an ApiError with the server's messages.
  * Flags and experiments name variations by key on the server; here, by index (flag.js, fromWire and toWire): they
  * are converted on the way in and out, so the pages never see a key. */
export class ApiError extends Error {
  constructor(errors, status = null) {
    super(errors.join('\n'))
    this.errors = errors
    this.status = status
  }
}

async function request(method, path, body) {
  let response
  try {
    response = await fetch(`/api${path}`, {
      method,
      headers: body === undefined ? {} : { 'Content-Type': 'application/json' },
      body: body === undefined ? undefined : JSON.stringify(body)
    })
  } catch {
    throw new ApiError(['The server is not reachable'])
  }
  const json = await response.json().catch(() => null)
  if (!response.ok) throw new ApiError(json?.errors ?? [`HTTP ${response.status}`], response.status)
  return json
}

const e = encodeURIComponent

/** Features, flags and segments belong to a project in an environment. */
const scope = (project, env) => `/projects/${e(project)}/environments/${e(env)}`

/** A FeatureView with its flag by index. */
const feature = (view) => (view?.flag ? { ...view, flag: { ...view.flag, config: fromWire(view.flag.config) } } : view)
const features = (views) => views.map(feature)
const experiments = (list) => list.map(experimentFromWire)

export const api = {
  environments: () => request('GET', '/environments'),
  createEnvironment: (name) => request('POST', '/environments', { name }),
  projects: () => request('GET', '/projects'),
  /** The kinds of context of the organization (defined, and in use but not defined), with where they are used. */
  kinds: () => request('GET', '/kinds'),
  /** Creates a kind, or edits its description: { keyScope: 'project' | 'global', description }. */
  saveKind: (name, kind) => request('PUT', `/kinds/${e(name)}`, kind),
  deleteKind: (name) => request('DELETE', `/kinds/${e(name)}`),
  createProject: (name) => request('POST', '/projects', { name }),
  features: (project, env) => request('GET', `${scope(project, env)}/features`).then(features),
  feature: (project, env, name) => request('GET', `${scope(project, env)}/features/${e(name)}`).then(feature),
  checkRule: (project, env, feature, rule) =>
    request('POST', `${scope(project, env)}/features/${e(feature)}/check-rule`, { rule }),
  /** Saving a flag that changes who reaches a running experiment fails with 409, unless `newIteration`: it then starts
    * the experiment's next iteration. */
  /** What people say of a feature (description, tags, links), for all the environments of its project. */
  saveFeatureSettings: (project, env, feature, settings) =>
    request('PUT', `${scope(project, env)}/features/${e(feature)}/settings`, settings),
  saveFlag: (project, env, name, config, newIteration = false) =>
    request('PUT', `${scope(project, env)}/flags/${e(name)}${newIteration ? '?newIteration=true' : ''}`, toWire(config)).then(feature),
  /** The running experiments whose audience saving the flag (as edited) changes: [{ experiment, name, rule, takers, reasons }]. */
  audience: (project, env, feature, flag) => request('POST', `${scope(project, env)}/features/${e(feature)}/audience`, toWire(flag)),
  deleteFlag: (project, env, feature) => request('DELETE', `${scope(project, env)}/flags/${e(feature)}`),
  deleteFeature: (project, env, feature) => request('DELETE', `${scope(project, env)}/features/${e(feature)}`),
  /** What a flag (as edited) serves for a context: values by kind.name. */
  /** The rules of a flag (as edited) evaluation never gets to: [{ index, reach: 'never' | 'shadowed', by }]. */
  reach: (project, env, feature, flag) => request('POST', `${scope(project, env)}/features/${e(feature)}/reach`, toWire(flag)),
  evaluate: (project, env, feature, flag, context) =>
    request('POST', `${scope(project, env)}/features/${e(feature)}/evaluate`, { flag: toWire(flag), context }),
  segments: (project, env) => request('GET', `${scope(project, env)}/segments`),
  /** Saving a segment that changes who reaches running experiments fails with 409, unless `newIteration`. */
  saveSegment: (project, env, segment, newIteration = false) =>
    request('PUT', `${scope(project, env)}/segments/${e(segment.name)}${newIteration ? '?newIteration=true' : ''}`, segment),
  deleteSegment: (project, env, name) => request('DELETE', `${scope(project, env)}/segments/${e(name)}`),
  /** The metrics of a project: its local ones, then the global ones (`scope`: 'local' or 'global'; `sources`: whose
    * events count), with where they were published (and their events of the last 7 days). */
  metrics: (project, env) => request('GET', `${scope(project, env)}/metrics`),
  /** Defines a local metric of the project: { unitKind, value, better }. */
  saveLocalMetric: (project, env, name, definition) => request('PUT', `${scope(project, env)}/metrics/${e(name)}`, definition),
  setLocalMetricBetter: (project, env, metric, better) =>
    request('PUT', `${scope(project, env)}/metrics/${e(metric)}/better`, { better }),
  deleteLocalMetric: (project, env, name) => request('DELETE', `${scope(project, env)}/metrics/${e(name)}`),
  /** The global metrics of the organization. */
  globalMetrics: () => request('GET', '/metrics'),
  /** Defines or edits a global metric: { unitKind, value, better, sources }. */
  saveGlobalMetric: (name, definition) => request('PUT', `/metrics/${e(name)}`, definition),
  setGlobalMetricBetter: (metric, better) => request('PUT', `/metrics/${e(metric)}/better`, { better }),
  /** Makes the local metrics of that name one global metric, their projects its sources. */
  promoteMetric: (name) => request('POST', `/metrics/${e(name)}/promote`),
  deleteGlobalMetric: (name) => request('DELETE', `/metrics/${e(name)}`),
  /** Events the server refused, by service and reason: [{ service, reason, events, firstAt, lastAt }]. */
  rejections: (project, env) => request('GET', `${scope(project, env)}/events/rejections`),
  clearRejections: (project, env) => request('DELETE', `${scope(project, env)}/events/rejections`),
  /** { strictMetrics, hashUnitKeys }: publications may only name defined metrics; SDKs hash unit keys. */
  organizationSettings: () => request('GET', '/organization/settings'),
  saveOrganizationSettings: (settings) => request('PUT', '/organization/settings', settings),
  /** Experiments: all of them, or a feature's. */
  experiments: (project, env, feature) =>
    request('GET', `${scope(project, env)}/experiments${feature ? `?feature=${e(feature)}` : ''}`).then(experiments),
  experiment: (project, env, id) => request('GET', `${scope(project, env)}/experiments/${e(id)}`).then(experimentFromWire),
  /** Starts one on the saved rollout of a rule (its id, or 'fallthrough'): { rule, name, hypothesis, metrics, control, continue }.
    * The variations named by key here (control). */
  startExperiment: (project, env, feature, start) =>
    request('POST', `${scope(project, env)}/features/${e(feature)}/experiments`, start).then(experimentFromWire),
  /** { winner, serveWinner }: the winner by key. */
  stopExperiment: (project, env, id, stop) => request('POST', `${scope(project, env)}/experiments/${e(id)}/stop`, stop).then(experimentFromWire),
  /** { name, hypothesis, metrics, control }: the control by key. */
  editExperiment: (project, env, id, edit) => request('PUT', `${scope(project, env)}/experiments/${e(id)}`, edit).then(experimentFromWire),
  /** The results of an iteration (by default the last) by a metric (by default the primary one). */
  experimentResults: (project, env, id, iteration, metric) => {
    const query = new URLSearchParams()
    if (iteration != null) query.set('iteration', iteration)
    if (metric) query.set('metric', metric)
    return request('GET', `${scope(project, env)}/experiments/${e(id)}/results?${query}`).then(resultsFromWire)
  },
  /** The results of an iteration by several metrics, in one request (and one query on the server). */
  experimentResultsOf: (project, env, id, iteration, metrics) => {
    const query = new URLSearchParams()
    if (iteration != null) query.set('iteration', iteration)
    query.set('metrics', metrics.join(','))
    return request('GET', `${scope(project, env)}/experiments/${e(id)}/results/all?${query}`).then((all) => all.map(resultsFromWire))
  }
}

/** Routes: #/{project}/{env} lists the features of a project in an environment, #/{project}/{env}/feature/{name}
  * edits one, #/{project}/{env}/segments lists the segments, #/{project}/{env}/metrics the metrics,
  * #/{project}/{env}/experiments the experiments (?q=, ?feature=, ?rule= filter them), .../experiments/{id} shows one. */
export const listHash = (project, env) => `#/${e(project)}/${e(env)}`
export const segmentsHash = (project, env) => `#/${e(project)}/${e(env)}/segments`
export const metricsHash = (project, env) => `#/${e(project)}/${e(env)}/metrics`
/** The organization's page (what every project shares), opened from a project and environment to go back to. */
export const organizationHash = (project, env, section = 'contexts') => `#/${e(project)}/${e(env)}/organization/${e(section)}`
/** A flag's page, on its `tab` (targeting by default); with `rule` (a rule's id, or 'fallthrough'), on that rule. */
export const featureHash = (project, env, feature, rule = null, tab = null) =>
  `#/${e(project)}/${e(env)}/feature/${e(feature)}${tab && tab !== 'targeting' ? `/${e(tab)}` : ''}${rule ? `?rule=${e(rule)}` : ''}`
export const experimentsHash = (project, env, filter = {}) => {
  const query = new URLSearchParams(Object.entries(filter).filter(([, v]) => v)).toString()
  return `#/${e(project)}/${e(env)}/experiments${query ? `?${query}` : ''}`
}
/** An experiment's page; `from`: the filters of the list it was opened from, which its back link returns to. */
export const experimentHash = (project, env, id, from = {}) => {
  const query = new URLSearchParams(Object.entries(from).filter(([, v]) => v)).toString()
  return `#/${e(project)}/${e(env)}/experiments/${e(id)}${query ? `?${query}` : ''}`
}

export function parseHash(hash) {
  const [path, search = ''] = hash.replace(/^#\/?/, '').split('?')
  const parts = path.split('/').filter((p) => p !== '').map(decodeURIComponent)
  const query = Object.fromEntries(new URLSearchParams(search))
  const [project = null, env = null] = parts
  if ((parts.length === 4 || parts.length === 5) && parts[2] === 'feature') return { project, env, name: parts[3], tab: parts[4] ?? 'targeting', query }
  if ((parts.length === 3 || parts.length === 4) && parts[2] === 'organization') return { project, env, page: 'organization', section: parts[3] ?? 'contexts', query }
  if (parts.length === 4 && parts[2] === 'experiments') return { project, env, page: 'experiment', id: parts[3], query }
  if (parts.length === 3 && ['segments', 'metrics', 'experiments'].includes(parts[2])) return { project, env, page: parts[2], query }
  return { project, env }
}

/** Server changes (metadata published, flags or segments saved: {project, environment}; projects or environments
  * created), with the connection state. EventSource reconnects by itself. */
export function subscribe({ onChange, onEnvironments, onProjects, onConnection }) {
  const events = new EventSource('/api/events')
  events.onopen = () => onConnection(true)
  events.onerror = () => onConnection(false)
  events.addEventListener('change', (event) => onChange(JSON.parse(event.data)))
  events.addEventListener('environments', () => onEnvironments())
  events.addEventListener('projects', () => onProjects())
  return () => events.close()
}
