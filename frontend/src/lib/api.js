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

/** A feature is addressed by environment, service and name: every environment has its own features and flags,
  * and two services may have features of the same name. */
const at = (env, service, what, feature) => `/environments/${e(env)}/services/${e(service)}/${what}/${e(feature)}`

export const api = {
  environments: () => request('GET', '/environments'),
  createEnvironment: (name) => request('POST', '/environments', { name }),
  features: (env) => request('GET', `/environments/${e(env)}/features`),
  feature: (env, service, feature) => request('GET', at(env, service, 'features', feature)),
  checkRule: (env, service, feature, rule) => request('POST', `${at(env, service, 'features', feature)}/check-rule`, { rule }),
  saveFlag: (env, service, feature, config) => request('PUT', at(env, service, 'flags', feature), config),
  deleteFlag: (env, service, feature) => request('DELETE', at(env, service, 'flags', feature)),
  deleteFeature: (env, service, feature) => request('DELETE', at(env, service, 'features', feature)),
  /** What a flag (as edited) serves for a context: values by kind.name. */
  evaluate: (env, service, feature, flag, context) =>
    request('POST', `${at(env, service, 'features', feature)}/evaluate`, { flag, context }),
  segments: (env) => request('GET', `/environments/${e(env)}/segments`),
  saveSegment: (env, segment) => request('PUT', `/environments/${e(env)}/segments/${e(segment.name)}`, segment),
  deleteSegment: (env, name) => request('DELETE', `/environments/${e(env)}/segments/${e(name)}`)
}

/** Routes: #/{env} lists the features of an environment, #/{env}/feature/{service}/{name} edits one,
  * #/{env}/segments lists its segments. */
export const listHash = (env) => `#/${e(env)}`
export const segmentsHash = (env) => `#/${e(env)}/segments`
export const featureHash = (env, service, feature) => `#/${e(env)}/feature/${e(service)}/${e(feature)}`

export function parseHash(hash) {
  const parts = hash.replace(/^#\/?/, '').split('/').filter((p) => p !== '').map(decodeURIComponent)
  if (parts.length === 0) return { env: null }
  if (parts.length === 4 && parts[1] === 'feature') return { env: parts[0], service: parts[2], name: parts[3] }
  if (parts.length === 2 && parts[1] === 'segments') return { env: parts[0], page: 'segments' }
  return { env: parts[0] }
}

/** Server changes (metadata published or flags saved: {environment, service}; environments created), with the
  * connection state. EventSource reconnects by itself. */
export function subscribe({ onChange, onEnvironments, onConnection }) {
  const events = new EventSource('/api/events')
  events.onopen = () => onConnection(true)
  events.onerror = () => onConnection(false)
  events.addEventListener('change', (event) => onChange(JSON.parse(event.data)))
  events.addEventListener('environments', () => onEnvironments())
  return () => events.close()
}
