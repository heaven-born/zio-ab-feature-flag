# zio-ab-feature-flag

Type-safe feature flags and experiments for Scala 3 / ZIO, in the style of LaunchDarkly.

| Module | What it is |
|---|---|
| `scala-rules-validator` | The rule language, feature descriptions, flag configs and `FlagChecker`: shared by the SDK and the server |
| `scala-zio-sdk` | The SDK: typed features, `variation` / `variationDetail`, compiled rules, `RemoteFlags` (live flags from the server) |
| `scala-zio-sdk-example` | Example apps: `Main` (flags from a JSON string), `LiveMain` (flags from the server, live) |
| `backend` | The flag server (ZIO HTTP + Postgres): metadata from SDKs, flags from the UI, streamed to SDKs |
| `frontend` | The UI (Svelte): features, flags, rules, rollouts |

## Running everything

Run these in this order:

```bash
docker compose up -d
```

```bash
sbt backend/run
```

```bash
npm --prefix frontend install && npm --prefix frontend run dev
```

```bash
FLAGS_ENV=development sbt "zioSdkExample/runMain org.bvakulenko.zio.abff.example.LiveMain"
```

```bash
FLAGS_ENV=production sbt "zioSdkExample/runMain org.bvakulenko.zio.abff.example.LiveMain"
```

- **Postgres** runs on port 5433.
- **The backend** runs on http://localhost:8080. Settings come from `PORT`, `DB_URL`, `DB_USER` and `DB_PASSWORD`.
- **The database schema** comes from the Flyway migrations in `backend/src/main/resources/db/migration`, applied when the backend starts. To change it, add `V2__...sql` and so on: never edit a migration that has already been applied.
- **The UI** runs on http://localhost:5173 and proxies `/api` to the backend.
- **The example app** publishes its features at startup, so they appear in the UI. When you save a flag, the app prints what it now serves.
- **If the backend is down**, the app keeps the last flags it received (or the defaults) and reconnects with a backoff.

## Environments

Every environment (`development` and `production` to start with; add more in the UI's environment switcher) has its
own features and flags. Features are per environment too, because each environment runs its own version of the code.
An SDK names its environment in `RemoteConfig.environment`; the server refuses environments that were not created.

## Flags

The UI configures a flag and the server checks it. The SDK then evaluates it in this order:

1. **Off**: the off variation.
2. **Individual targets**: the contexts whose key (by default the feature's single `Key` attribute) is listed for a
   variation get it.
3. **Rules**, in order: the first that matches serves a variation or a percentage rollout.
4. **The default rule** (fallthrough): a variation or a rollout.

### Variation types

A feature serves `Boolean`, `String`, `Int`, `Double`, an enum, or any type with a zio-json `JsonCodec` (as JSON).
An enum whose cases have no parameters derives its type:

```scala
enum Recommender derives VariationType:
  case Off, Popular, Personal
```

Its values are the names of its cases. The SDK publishes them with the feature, the UI offers exactly them (like
`false` and `true` for a boolean), and the server refuses any other value.

### Rules

| | |
|---|---|
| Comparisons | `age >= 18`, `country != "DE"`, `country in ["DE", "AT"]` |
| Strings | `email endsWith "@acme.com"`, `startsWith`, `contains` (a substring), `matches` (a regular expression) |
| Lists | `tags contains "vip"` |
| Versions | `version(appVersion) >= "2.1"`: `2.0` = `2.0.0`, and `1.0.0-rc.1` < `1.0.0` |
| Dates | `since < "2025-01-01"`, for `java.time.LocalDate` attributes |
| Segments | `segment "staff"` |
| Combining | `and`, `or`, parentheses |

A **segment** is a named group of contexts of one kind, listed by key. You create segments per environment on the UI's
Segments page, and every service's flags in that environment can use them. A segment that a flag still uses cannot be
deleted.

### In the UI

- **Try it**: the flag editor evaluates the flag as you edit it, saved or not, for a context you type in. It shows the
  variation and the reason.
- **Removed features**: a feature that its service no longer publishes is marked "not in code". It keeps its flag until
  you delete it.

### When the server is down

`RemoteFlags.layer` needs a `FlagCache`: where the SDK keeps the last flags it received. When a service starts while
the flag server is down, it serves those flags instead of the defaults until it connects. The SDK has no storage of its
own. Implement `FlagCache` (`load` and `save` of `CachedFlags` by environment and service) on a file, Redis or
anything else, and provide its layer. `FlagCache.none` means no cache. A cache that fails or takes longer than
`RemoteConfig.cacheTimeout` is logged and skipped: it never stops the service.

### In tests

`TestFlags.layer` provides a `FlagStore` together with `TestFlags`. Use `TestFlags` to set typed values from code, with
no server and no JSON:

- `set(NewCheckout, true)` sets the value for everyone;
- `set(Layout, "grid", "bob")` sets it for the contexts with those keys;
- `clear(NewCheckout)` returns the feature to its default.

## API

Features and flags belong to a service: the SDK publishes them with `RemoteConfig.service`, so two services may have
features of the same name. The UI shows them as `service / feature`.

| | |
|---|---|
| `POST /api/sdk/metadata` | An SDK publishes `{environment, service, features: [FeatureDescription]}` |
| `GET /api/sdk/flags?environment=...&service=...` | Server-Sent Events. An `event: flags` with `{flags, segments}` for the service in the environment, sent on connect and after every change. A heartbeat comment every 15 s |
| `GET /api/environments`, `POST /api/environments` | Lists the environments, or creates one from `{name}` |
| `GET /api/environments/{env}/features` | The features of every service in the environment, each with its flag and the problems of a flag the current metadata no longer fits |
| `GET /api/environments/{env}/services/{service}/features/{name}` | One feature |
| `POST /api/environments/{env}/services/{service}/features/{name}/check-rule` | `{rule}` → `{errors}`. Used for live rule checks in the UI |
| `PUT /api/environments/{env}/services/{service}/flags/{name}` | Saves a flag after checking it with `FlagChecker`. Invalid flags get a 400 with `{errors}` |
| `DELETE /api/environments/{env}/services/{service}/flags/{name}`, `DELETE .../features/{name}` | Deletes a flag, or a feature together with its flag |
| `POST /api/environments/{env}/services/{service}/features/{name}/evaluate` | `{flag, context}` → `{variation, value, reason, ruleIndex, inExperiment}`: a preview |
| `GET /api/environments/{env}/segments`, `PUT/DELETE .../segments/{name}` | Segments of the environment. A segment that a flag uses cannot be deleted |
| `GET /api/events` | Server-Sent Events for the UI: `event: change` with `{environment, service}`, and `event: environments` |
