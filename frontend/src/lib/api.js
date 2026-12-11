/** The backend's API (proxied by Vite under /api). Failures throw an ApiError with the server's messages. */
export class ApiError extends Error {
  constructor(errors) {
    super(errors.join('\n'))
    this.errors = errors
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
  if (!response.ok) throw new ApiError(json?.errors ?? [`HTTP ${response.status}`])
  return json
}

const e = encodeURIComponent

/** Features, flags and segments belong to a project in an environment. */
const scope = (project, env) => `/projects/${e(project)}/environments/${e(env)}`

export const api = {
  environments: () => request('GET', '/environments'),
  createEnvironment: (name) => request('POST', '/environments', { name }),
  projects: () => request('GET', '/projects'),
  createProject: (name) => request('POST', '/projects', { name }),
  features: (project, env) => request('GET', `${scope(project, env)}/features`),
  feature: (project, env, feature) => request('GET', `${scope(project, env)}/features/${e(feature)}`),
  checkRule: (project, env, feature, rule) =>
    request('POST', `${scope(project, env)}/features/${e(feature)}/check-rule`, { rule }),
  saveFlag: (project, env, feature, config) => request('PUT', `${scope(project, env)}/flags/${e(feature)}`, config),
  deleteFlag: (project, env, feature) => request('DELETE', `${scope(project, env)}/flags/${e(feature)}`),
  deleteFeature: (project, env, feature) => request('DELETE', `${scope(project, env)}/features/${e(feature)}`),
  /** What a flag (as edited) serves for a context: values by kind.name. */
  evaluate: (project, env, feature, flag, context) =>
    request('POST', `${scope(project, env)}/features/${e(feature)}/evaluate`, { flag, context }),
  segments: (project, env) => request('GET', `${scope(project, env)}/segments`),
  saveSegment: (project, env, segment) => request('PUT', `${scope(project, env)}/segments/${e(segment.name)}`, segment),
  deleteSegment: (project, env, name) => request('DELETE', `${scope(project, env)}/segments/${e(name)}`),
  /** The metrics SDKs published, with their events of the last 7 days. */
  metrics: (project, env) => request('GET', `${scope(project, env)}/metrics`),
  /** The experiments of a feature, judged by a metric, from `since` (epoch ms; by default, when the flag was saved). */
  results: (project, env, feature, metric, since) =>
    request('GET', `${scope(project, env)}/features/${e(feature)}/results?metric=${e(metric)}${since == null ? '' : `&since=${since}`}`)
}

/** Routes: #/{project}/{env} lists the features of a project in an environment, #/{project}/{env}/feature/{name}
  * edits one, #/{project}/{env}/segments lists the segments, #/{project}/{env}/metrics the metrics. */
export const listHash = (project, env) => `#/${e(project)}/${e(env)}`
export const segmentsHash = (project, env) => `#/${e(project)}/${e(env)}/segments`
export const metricsHash = (project, env) => `#/${e(project)}/${e(env)}/metrics`
export const featureHash = (project, env, feature) => `#/${e(project)}/${e(env)}/feature/${e(feature)}`

export function parseHash(hash) {
  const parts = hash.replace(/^#\/?/, '').split('/').filter((p) => p !== '').map(decodeURIComponent)
  const [project = null, env = null] = parts
  if (parts.length === 4 && parts[2] === 'feature') return { project, env, name: parts[3] }
  if (parts.length === 3 && ['segments', 'metrics'].includes(parts[2])) return { project, env, page: parts[2] }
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
