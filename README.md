# zio-ab-feature-flag

Type-safe feature flags and experiments for Scala 3 / ZIO, in the style of LaunchDarkly.

| Module | What it is |
|---|---|
| `scala-rules-validator` | The rule language, feature descriptions, flag configs and `FlagChecker`: shared by the SDK and the server |
| `scala-zio-sdk` | The SDK: typed features, `variation` / `variationDetail`, compiled rules, `RemoteFlags` (live flags from the server) |
| `scala-zio-sdk-example` | Example apps: `Main` (flags from a JSON string), `LiveMain` (flags from the server, live) |
| `backend` | The flag server (ZIO HTTP + Postgres): feature metadata published by the sbt tasks, flags from the UI, streamed to SDKs |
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
sbt "zioSdkExample/featuresPublish development" "zioSdkExample/featuresPublish production"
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
- **The example's features** are published by `featuresPublish` (see [Feature metadata](#feature-metadata)), so they appear in the UI. When you save a flag, the app prints what it now serves.
- **If the backend is down**, the app keeps the last flags it received (or the fallbacks) and reconnects with a backoff.

## Projects and environments

A **project** holds the features of a product, with their flags and segments, whichever apps use them: several apps
(microservices, say) may use the features of one project, and then get the same flags. Pick it in the UI's project
switcher, next to the environment; create one there too.

Every **environment** (`development` and `production` to start with) has its own features, flags and segments in each
project. Features are per environment too, because each environment runs its own version of the code.

An app names both in `RemoteConfig(baseUrl, ProjectName("shop"), EnvironmentName("production"))`. The server refuses projects and environments that
were not created in the UI.

Names that address things on the server are types of their own, not strings: `ProjectName`, `EnvironmentName`,
`FeatureName`, `RuleId` (opaque types over String, in scala-rules-validator, shared by the SDK and the server). One
cannot be passed for another, nor compared with a String. `ProjectName("shop")` checks the name and throws on an
invalid one; `ProjectName.parse` returns an Either.

## Flags

The UI configures a flag and the server checks it. The SDK then evaluates it in this order:

1. **Off**: the off variation.
2. **Individual targets**: the contexts whose key (by default the feature's single `Key` attribute) is listed for a
   variation get it.
3. **Rules**, in order: the first that matches serves a variation or a percentage rollout. A rule turned off
   (`disabled`) is kept and skipped.
4. **The default rule** (fallthrough): a variation or a rollout.

When the flag cannot be evaluated (there is no flag, it does not fit the feature, or no flags have come yet), the SDK
serves the feature's **fallback**, given in the code with each feature:
`case NewCheckout extends ShopFeatures[Customer, Boolean](false)`. Make it the safe value: what the code should do if
the flag system is down. The off variation and the default rule are set in the UI, per environment.

### Variation types

A feature serves `Boolean`, `String`, `Int`, `Double`, an enum, or any type with a zio-json `JsonCodec` (as JSON).
An enum whose cases have no parameters derives its type:

```scala
enum Recommender derives VariationType:
  case Off, Popular, Personal
```

Its values are the names of its cases. They are published with the feature, the UI offers exactly them (like
`false` and `true` for a boolean), and the server refuses any other value.

Where the UI names a variation (lists, rollouts, folded rules, targets, experiments), a boolean or an enum shows its
value and the others their index with the value: `#1 grid`. A string is cut to 35 characters (the whole value in a
hover title). A JSON value is not shown there: it reads `■ #2 json`, and `json` opens a popup with the value
formatted and highlighted, with Copy. Next to a list of JSON variations (one variation, the off variation, the
control), an eye shows the JSON of the one picked. The fields where the variations are edited show them in full.

### Variation keys

Every variation of a flag has a **key**, given when it is created and never changed: rules, rollouts, targets, the
off variation, experiments and their results name it by its key, not by its position or value. Reordering or
removing variations, or editing a value, never moves results to another variation, and a new variation never takes
an old key. New keys are random (`39ab1fef`); a new boolean or enum flag keys its variations by value (`true`,
`Popular`). `variationDetail` reports the key served as `variant` (OpenFeature's variant), and exposures carry it.
The Variations tab shows each key next to its value. Variations from before keys were keyed by their index (`"0"`,
`"1"`…), so what named them then still names them.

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

A **segment** is a named group of contexts of one kind, listed by key. You create segments per project and environment
on the UI's Segments page (*+ New segment*, or a click on a segment, opens it in a popup), and every flag of the
project in that environment can use them. A segment that a flag still uses cannot be deleted. Its kind is picked from
the kinds of context defined in Organization → Contexts.

### Kinds of context

The kinds of context (`customer`, `account`…) are defined once for the whole organization, in the UI's
**Organization** page (*⚙ Organization* in the top bar, next to the project; its *Contexts* tab), by the name the code gives them (`ContextKind[Customer, "customer"]`). The server only accepts what uses them:
publishing features or metrics, or saving a segment, with a kind not defined there is refused (nothing defines a kind
by publishing it). Each kind has a **key scope**, fixed once it is created:

- **per project**: each project has its own ids for it (a customer of one product); its keys join only within a project;
- **global ids**: the same ids in every project (a user signed in everywhere); its keys can join across projects.

A kind also declares its **key attribute**: its name and type (`string` or `int`), the same in every feature, as
`"id" -> Key(_.id)` in `ContextKind`. The server checks everything that lists keys against it:

- publishing features: a field marked as the key of a kind must be that attribute (name and type), the attribute of
  that name must be marked as the key, and a kind that declares no key cannot have one;
- segments: only of kinds that declare a key, with values of its type (`int`: whole numbers);
- individual targets: values of the type of their attribute;
- changing a kind's key: refused while its segments hold values of another type, and removing it while it has segments.

The Contexts page shows the keys published features mark, and flags any that differ from the declared one.

SDKs send unit keys hashed from the kind and the key only (`sha256(kind|key)`, not the project), so the server never
sees raw ids; a hash, not anonymity (predictable keys can be guessed). The key scope is applied by the server, when
it computes the results of an experiment (see Metrics below). Whether keys are hashed is one setting of the
organization (**Hashed unit keys**, Organization → Global metrics, on by default): every batch of events says how its
keys are (`hashedKeys`, from `hashUnitKeys` of the SDK's AnalyticsConfig), and a batch sent the other way is refused
with 400, as hashed and raw keys never join.

A metric is measured on a kind that declares a key (metrics identify units by it), and an experiment's rollout buckets
by the key of a kind (Bucket by another attribute, such as `customer.email`, is refused for an experiment: its
exposures would carry emails, its metric events ids, and nothing would join).

### Metrics

A metric is **local** (a project's own) or **global** (the organization's):

- A **local** metric belongs to a project: only the events that project sends count, in its experiments. Other
  projects may have local metrics of the same name: they are independent. Listed on the project's **Metrics** page.
- A **global** metric is shared: an experiment of any project can use it, and counts the events of its **sources**,
  an explicit list of projects kept in **Organization → Global metrics**. A project not listed may not publish it,
  so a new service never changes running experiments by itself (adding a source changes the results of the
  experiments using the metric from then on; the server keeps when each project was a source, so the events of a
  project count only while it was one, and past results never change). It is measured on a kind with global ids
  (Contexts). A global name is the organization's: no project may have a local metric of that name. Projects' Metrics
  pages list the global metrics too, marked, read-only.
- SDKs publish the metrics of the code when they start (`POST …/metrics` of their project and environment). A global
  metric's name: the project must be a source, and the definition (unit kind, value type) match. A local metric of
  the project: the definition must match. A new name becomes a local metric of the project, unless **Only defined
  metrics** (strict, off by default) is on: then it is refused, to be defined first (a project's Metrics page, or
  the API). A refused publication is refused whole.
- **Make global** (on a project's Metrics page): the local metrics of that name, in every project, become one global
  metric, their projects its sources. They must be defined alike, on a kind with global ids.
- A metric's unit kind and value type are fixed once defined; which way it improves can change.
- The pickers of an experiment's metrics, and every results table, say what counts ("Local to shop: counted from
  shop's events only", "Global metric: counted from the events of its source projects", which a click lists), and
  warn when none of those projects publishes the metric.
- **Refused events.** Events that could never count are dropped and counted by service and reason, shown on the
  project's Metrics page (*Clear* once the service is fixed): an exposure to a feature the project does not have, or
  on a kind not defined or without a key; a metric event of a metric not defined for the project (neither local, nor
  global with the project as a source), on another kind than the metric's, or with a value its type does not have.

## Experiments

An **experiment** tests the percentage rollout of a rule (or of the default rule), as in LaunchDarkly: it has a name, a
hypothesis, the metrics that judge it (the primary one first) and iterations.

- **Start** it from the rule, in the flag editor (once the rollout is saved): *Start experiment*. The
  rollout is then marked as one, so the SDK sends exposures for it.
- **A running experiment owns its rule.** Its condition, what it serves, its weights and Bucket by are locked in the
  editor, and the server refuses a save that would change them or delete the rule; only the rule's name and the
  control can change. To change the rule: stop the experiment, edit and save the rule, start it again.
- **Iterations.** Every start is an iteration, with a snapshot of what it tests: the rule's name and condition, the
  variations, the split, the control, the unit, the seed. A stopped experiment runs again as a new iteration: *Start
  experiment* on a rule that ran one runs its last experiment again (a different experiment can be started instead,
  for a new hypothesis), and *Run again* on an experiment's page runs that one, with *Reshuffle units* (a new seed) on by default. The start dialog shows what the iteration will test
  and what changed since the last one; an experiment's page shows
  what each iteration changed.
- **Rules above.** Contexts the targets and the rules above an experiment's rule match never reach it. Saving an
  edit above it that changes who reaches it (a rule added, changed, moved or deleted there) asks first, and starts its
  next iteration, so an iteration's results cover one audience. An edit proven to keep the audience (a rule above that
  meets none of its contexts, or takes only contexts the rules above already took; rules above reordered) saves as
  usual. The editor marks the rules that would start a new iteration (`POST …/features/{name}/audience`); a save
  without `?newIteration=true` that would is refused with 409. Saving a segment asks the same, when a rule above a running experiment (or its own rule)
  uses it and the edit changes who reaches it (`PUT …/segments/{name}?newIteration=true`). The default rule's audience reads "everyone except:
  …"; starting an experiment on it warns that every rule added above changes it.
- **Guardrails.** The secondary metrics of an experiment guard against harm: its page warns when a variation moves
  one the wrong way (worse at p < 0.05, probably worse at p < 0.1). Which way a metric improves is set on the Metrics
  page (`PUT …/metrics/{name}/better`, or `PUT /api/metrics/{name}/better` for a global one), not in the code: higher by default, lower for one that should fall
  (returns, errors); publishing the metric again keeps it.
- **Results** count each unit with the variation it saw first (intention-to-treat), whatever it saw after: units
  leaving the experiment, or seeing another variation, dilute the comparison but never skew it.
- **Stop** it from the rule or from its page, picking a winner, which its rule can then serve instead of the rollout.
- The **Experiments** tab lists them, running and stopped, with a search (name, feature, rule, hypothesis, metric). A
  feature's page has its own Experiments tab, where a rule's *experiments of this rule* link leads.
- **An experiment's page** shows one iteration, the latest by default, the answer first:
  - under the title: the feature and the rule (links to them), how long the iteration ran or has been running, and
    the iteration picker (when there are several), which switches the whole page;
  - **the verdict**, one line: the winner of a stopped experiment, else what the primary metric says: a variation
    better or worse than the control (lift, 95% interval, p-value), no significant difference yet, or no exposures;
  - **Results**: the guardrail warnings; the primary metric in full (units, shares against the rollout, conversion
    or mean, lift, p-value, a sample ratio mismatch warning); the secondary metrics in short, a row per variation,
    each unfolding to its full table; and any other metric of the project, on demand;
  - **Enough data?**, under the primary metric: the smallest lift the units so far would show, and how many units
    each variation needs to show a lift one picks (1–20%), with how far along it is and, while it runs, how many
    more days at its pace. A two-sided test at p < 0.05 with 80% power, the control's variance (sent with the results)
    taken for every variation. Stopping as soon as a result looks significant finds false winners: wait for the units;
  - **Setup**, folded: the hypothesis, the rule and its condition, the split, the control, the unit, the metrics, what
    changed since the iteration before (shown in the folded line when it reassigns units) and when it stopped.

## Feature metadata

The server shows a feature in the UI, and checks its flags, against its description: the variation type, the
fallback, the enum values and the fields of its context. The descriptions come from the code (`FeatureSchemas`), and
are published on purpose, not when the app starts. Then a feature can be set up before the code that uses it is
deployed, and deploys do not change what the UI shows.

The code that declares features names their project, for the tools:

```scala
object ShopManifest extends ProjectManifest(ProjectName("shop")):
  def descriptions = FeatureSchemas[ShopFeatures, RequestInfo].descriptions
```

and its project gets the sbt tasks with `.settings(featureTasks("org.bvakulenko.zio.abff.example.ShopManifest"))`:

| | |
|---|---|
| `featuresGenerate [Feature ...]` | Writes the descriptions of all features, or of the named ones, to `features/<project>/<Feature>.json`. Commit them: the PR shows what changes for the flags. Generating all deletes the files of features the code no longer has |
| `featuresPublish <environment> [Feature ...]` | Publishes the files of all features, or of the named ones, to the environment at `FLAGS_URL` (`http://localhost:8080` by default). A feature the server already has, described otherwise, fails the publication and nothing is written |
| `featuresPublish <environment> --override ...` | Replaces the server's descriptions instead. It lists the flags that no longer fit |
| `featuresPublish <environment> --prune` | With all features: marks the project's features without a file as "not in code". When several code bases publish to one project, only one that has all of its features may prune |

A feature the server has with the same description is left as it is, so publishing again is harmless. The tasks
warn when the files differ from the code.

A publication is checked whole before anything is written (descriptions from other clients than the Scala SDK may be
wrong): types are known ones (a field `int`, `double`, `string`, `date` or `list[...]`; variations `boolean`,
`string`, `int`, `double`, `json`, `enum`), the fallback is a value of the variation type, an enum has distinct
values (and only an enum has values), a field is described once, a key is string or int and is the key its kind
declares, and every kind is defined.

From code, the same with `FeatureManifest` (`of`, `select`, `write`, `read`) and `MetadataClient` (`fetch`,
`publish`, `check`).

**At startup**, `RemoteFlags` checks the server's descriptions of the project's features against the code. If the
server has something the code does not (another variation type, an enum value, a field or its type), the layer fails
with `IncompatibleFeatures` and the app does not start. Features the server does not have are logged: they serve their
fallbacks. If the server cannot be reached at startup, the check runs when it connects, and a misfit is logged.
`RemoteConfig.checkFeatures = false` turns the check off.

### In the UI

A feature's page has tabs, each at its own address (`#/{project}/{env}/feature/{name}/{tab}`). Save, Discard and the
On/Off switch are in the header, for all the tabs; a tab with unsaved changes has a dot, and a yellow `!` next to Save
says the flag has some.

- **Targeting**: individual targets, the rules and the default rule, in the order they are evaluated. A rule's id in
  the address (`?rule=…`) scrolls to it. Each rule has an on/off switch: an off rule is kept, greyed and skipped by
  evaluation (in the SDK, Try it and the reach hints), so the rules below it get its contexts. Turning off a rule
  above a running experiment changes who reaches it (a new iteration, as for any edit there); a rule an experiment runs
  on cannot be turned off until it stops. Its ⋯ menu: Duplicate (a copy below it, with its own id and no experiment),
  Move to top, Move to bottom, Delete. A flag of three rules or more opens with them folded (number, name, condition, what each
  serves, ⚠ when one has a problem); a rule linked to, or added, opens unfolded.
- **Variations**: the variations with their keys, the fallback in the code (by value for a boolean or an enum, by
  index otherwise), and the off variation: what everyone gets while the flag is off.
- **Experiments**: the experiments of the feature, by rule when a rule links here.
- **Context**: the attributes rules can use, as the code publishes them.
- **History**: not implemented yet.
- **Settings**:
  - **About**: a description, tags and links (a ticket, a design, docs). Shared by all the environments of the project
    and saved on their own, not with the flag. The feature list shows the tags (click one to filter by it), and its
    search matches the name, the tags and the description.
  - **Lifecycle**: not implemented yet (temporary or permanent, a removal date, stale flags).
  - **Variation colors**: how the variations are marked on the page and in experiments. No two share a color.
  - **Danger zone**: deleting the flag or the feature.

- **Try it**: a panel opened from the header, beside any tab. It evaluates the flag as you edit it, saved or not, for
  a context you type in, and shows the variation and the reason. The context is kept in the browser per project, by
  attribute: another feature with the same attributes starts from it.
- **Removed features**: a feature that `featuresPublish --prune` no longer has is marked "not in code". It keeps its
  flag until you delete it.

### When the server is down

`RemoteFlags.layer` needs a `FlagCache`: where the SDK keeps the last flags it received. When a service starts while
the flag server is down, it serves those flags instead of the fallbacks until it connects. The SDK has no storage of its
own. Implement `FlagCache` (`load` and `save` of `CachedFlags` by project and environment) on a file, Redis or
anything else, and provide its layer. `FlagCache.none` means no cache. A cache that fails or takes longer than
`RemoteConfig.cacheTimeout` is logged and skipped: it never stops the service.

With neither (the server gives no flags in `RemoteConfig.initialWait`, and no cache has them), `RemoteConfig.withoutFlags`
decides. The fallbacks in the code may be behind the flags (a feature on for everyone for months, its fallback still
`false`; a feature turned off in an incident), so the default does not serve them:

- `WithoutFlags.FailStart` (the default): building `RemoteFlags.layer` fails with `NoFlags`, its message saying how to
  change that. A deploy then waits on the old instances;
- `WithoutFlags.ServeFallbacks`: the service starts serving the fallbacks until the flags come, and logs a warning
  every `RemoteConfig.fallbackWarning` (30 s) meanwhile. The gauge `abff_serving_fallbacks` is 1 while it does.

`RemoteFlags.layer` also provides `FlagsReady`: `ready` is true once the service has flags, from the server or the
cache. Wire it to a readiness probe, so an instance gets traffic only when it serves the flags. The live example serves it at
`GET /health/ready` (200 or 503), next to `GET /health/live`, on `HEALTH_PORT` (9090 by default).

Every `EvaluationDetail` says where the flags stood (`flags`, a `FlagState`): `Live` (streamed while connected, or set
in code), `Cached` (from the FlagCache, the server not reached since the start), `Stale` (from the server, but the
connection is lost) or `NotReady` (none yet: every feature serves its fallback, with `ErrorKind.NotReady`, while a
flag missing on the server is `ErrorKind.FlagNotFound`). A hook can count evaluations by state, to alert when they
run on cached or stale flags. Its reason also tells a rollout's pick from a fixed variation: `RuleMatch` and
`Fallthrough` have `split` when a rollout of several variations served it (the bucket of the context chose), and
`keyMissing` when the context had no value to bucket by (null or empty): it fell into the first bucket, as every
context without one does (OpenFeature's TARGETING_KEY_MISSING; the variation is still served).

### In tests

`TestFlags.layer` provides a `FlagStore` together with `TestFlags`. Use `TestFlags` to set typed values from code, with
no server and no JSON:

- `set(NewCheckout, true)` sets the value for everyone;
- `set(Layout, "grid", "bob")` sets it for the contexts with those keys;
- `clear(NewCheckout)` returns the feature to its fallback.

### Evaluation hooks

Hooks run around every evaluation of a `FeatureService`: to log, count or trace evaluations, or to record them in
your own pipeline. They are given to its layer, `FeatureServiceLive.layer[ShopFeatures, RequestInfo](hook1, hook2)`
(or `withAnalytics(...)`), and are shaped as OpenFeature's hooks, so that OpenFeature hooks can later run on them:

- `before`, in the order given; then, in reverse order, `after` (a variation was served) or `error` (the fallback
  was, with its `ErrorKind`); then `finallyAfter`, always, with what was served;
- each gets a `HookContext`: the feature, its variation type, its fallback, the provider, and, computed only when a
  hook reads them, the context's `attributes` by `kind.name` and its `targetingKey` (the single key attribute);
  `json(value)` gives a value as the server has it;
- a hook cannot change the context or the result, and a hook that fails is logged and skipped: the evaluation
  goes on;
- the exposures of experiments are recorded by a hook too: `Analytics.hook`, which `withAnalytics` puts first. An
  evaluation in an experiment carries its unit in `EvaluationDetail.experiment` (the rule, and the kind and value
  of the field its rollout buckets by), so any hook can send exposures elsewhere.

```scala
val logged = EvaluationHook.onEvaluation((c, d) => ZIO.logInfo(s"${c.feature}: ${d.variant} (${d.reason})"))
```

With no hooks, evaluation does nothing more than before.

## API

Features, flags, segments and metadata belong to a project in an environment, under
`/api/projects/{project}/environments/{env}` (written `…` below).

| | |
|---|---|
| `GET /api/projects`, `POST /api/projects` | Lists the projects, or creates one from `{name}` |
| `GET /api/environments`, `POST /api/environments` | Lists the environments, or creates one from `{name}` |
| `GET /api/kinds`, `PUT /api/kinds/{name}`, `DELETE /api/kinds/{name}` | The kinds of context, with where they are used; creates one or edits it from `{keyScope, description, key: {name, type}}` (`keyScope`: `project` or `global`, fixed once created; `key` optional, `type` `string` or `int`); deletes one nothing uses |
| `GET /api/metrics`, `PUT /api/metrics/{name}`, `PUT /api/metrics/{name}/better`, `DELETE /api/metrics/{name}` | The global metrics; defines or edits one from `{unitKind, value, better, sources}` (unit kind and value type fixed once defined); sets which way it improves; deletes one no experiment uses |
| `POST /api/metrics/{name}/promote` | Makes the local metrics of that name one global metric, their projects its sources |
| `GET …/metrics`, `PUT …/metrics/{name}`, `PUT …/metrics/{name}/better`, `DELETE …/metrics/{name}` | The metrics of a project (its local ones, then the global ones, with `scope` and `sources`); defines a local one from `{unitKind, value, better}`; sets which way it improves; deletes one no experiment of the project uses |
| `GET /api/organization/settings`, `PUT /api/organization/settings` | `{strictMetrics, hashUnitKeys}`: publications may only name defined metrics; SDKs send hashed unit keys |
| `GET …/events/rejections`, `DELETE …/events/rejections` | The events of a project and environment the server refused, by service and reason (`{service, reason, events, firstAt, lastAt}`); cleared |
| `GET …/metadata` | The project's feature descriptions in the environment (those still in the code) |
| `POST …/metadata` | Publishes `{features, mode: "fail" \| "override", prune}` → `{created, updated, unchanged, removed, problems}`. 409 in fail mode for a feature described otherwise |
| `GET /api/sdk/flags?project=...&environment=...` | Server-Sent Events. An `event: flags` with `{flags, segments}` of the project in the environment, sent on connect and after every change. A heartbeat comment every 15 s |
| `GET …/features` | The features, each with its flag and the problems of a flag the current metadata no longer fits |
| `GET …/features/{name}` | One feature, with its settings (description, tags, links) |
| `PUT …/features/{name}/settings` | `{description, tags, links: [{title, url}]}`: what people say of a feature, for all the environments of the project |
| `POST …/features/{name}/check-rule` | `{rule}` → `{errors}`. Used for live rule checks in the UI |
| `POST …/features/{name}/evaluate` | `{flag, context}` → `{variation, variant, value, reason, ruleIndex, inExperiment}`: a preview (`variation`: its index, `variant`: its key) |
| `PUT …/flags/{name}` | Saves a flag after checking it with `FlagChecker`. Invalid flags get a 400 with `{errors}` |
| `DELETE …/flags/{name}`, `DELETE …/features/{name}` | Deletes a flag, or a feature together with its flag |
| `GET …/segments`, `PUT/DELETE …/segments/{name}` | Segments. A segment that a flag uses cannot be deleted |
| `GET …/experiments[?feature=…]`, `GET …/experiments/{id}` | Experiments, with their iterations |
| `POST …/features/{name}/experiments` | Starts one on a rule: `{rule, name, hypothesis, metrics, control, continue}` |
| `GET …/experiments/{id}/results/all?iteration=&metrics=A,B` | The results of an iteration by several metrics (by default the experiment's own), in one query: what its page reads. A stopped iteration's are kept in memory once late events are in (10 minutes after its stop) |
| `POST …/experiments/{id}/stop`, `PUT …/experiments/{id}` | Stops one (`{winner, serveWinner}`), or edits its name, hypothesis and metrics |
| `GET …/experiments/{id}/results?iteration=&metric=` | The results of an iteration (by default the last) by a metric (by default the primary one) |
| `GET /api/events` | Server-Sent Events for the UI: `event: change` with `{project, environment}`, `event: projects`, `event: environments` |
