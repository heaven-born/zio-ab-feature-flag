package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{KindName, MetricDescription, MetricName, Rule, Rules}

/** A metric as defined: global (`project` none, `sources` its list) or local to `project`. */
final case class MetricDefinition(description: MetricDescription, project: Option[String], sources: List[String]):
  def name: MetricName = description.metric

/** What the rules of metrics are checked with: the kinds defined, the metrics defined, the projects, and whether only
  * defined metrics may be published (strict). */
final case class MetricCatalog(
  kinds: Map[KindName, KindView],
  globals: List[MetricDefinition],
  locals: List[MetricDefinition],
  projects: Set[String],
  strict: Boolean
):
  def global(name: MetricName): Option[MetricDefinition] = globals.find(_.name == name)
  def local(project: String, name: MetricName): Option[MetricDefinition] = locals.find(l => l.name == name && l.project.contains(project))

/** The business rules of metrics, by what is checked: any metric, a global or a local definition, a publication. */
object MetricRules:

  /** A global metric as defined in Organization → Global metrics: its sources by name. */
  final case class Global(description: MetricDescription, sources: List[String])
  /** A local metric of a project. */
  final case class Local(project: String, description: MetricDescription)
  /** The metrics a project's SDK publishes. */
  final case class Publication(project: String, metrics: List[MetricDescription])

  /** Of any metric: what it is measured on. */
  val measured: Rules[(MetricCatalog, MetricDescription)] = Rules(
    Rule.forEach("its unit kind is defined (Organization → Contexts)")((c, m) =>
      Option.when(!c.kinds.contains(m.unitKind))(s"no kind '${m.unitKind}'")
    ),
    Rule.forEach("its unit kind declares a key (a metric identifies its units by it)")((c, m) =>
      c.kinds.get(m.unitKind).filter(_.key.isEmpty).map(_ => s"${m.unitKind} declares none")
    )
  )

  private def fixed(existing: Option[MetricDefinition], m: MetricDescription): Option[String] =
    existing.map(_.description).filter(d => d.unitKind != m.unitKind || d.value != m.value).map(d => s"it is ${d.value} on ${d.unitKind}")

  val global: Rules[(MetricCatalog, Global)] =
    measured.on[(MetricCatalog, Global)]((c, g) => c -> g.description) ++ Rules(
      Rule.forEach("a global metric is measured on a kind with global ids (its events of several projects are about the same units)")((c, g) =>
        c.kinds.get(g.description.unitKind).filterNot(_.keyScope.contains(KeyScope.Global)).map(_ => s"${g.description.unitKind}'s ids are each project's")
      ),
      Rule.forEach("its sources are projects")((c, g) => g.sources.filterNot(c.projects).map(p => s"no project '$p'")),
      Rule.forEach("its unit kind and value type are fixed once defined")((c, g) => fixed(c.global(g.description.metric), g.description)),
      Rule.forEach("a new global metric is no project's local one (make it global from there: its projects become its sources)")((c, g) =>
        val clashing = c.locals.filter(_.name == g.description.metric).flatMap(_.project)
        Option.when(c.global(g.description.metric).isEmpty && clashing.nonEmpty)(s"local in ${clashing.mkString(", ")}")
      )
    )

  val local: Rules[(MetricCatalog, Local)] =
    measured.on[(MetricCatalog, Local)]((c, l) => c -> l.description) ++ Rules(
      Rule.that("a project has no local metric of a global one's name")((c, l) => c.global(l.description.metric).isEmpty),
      Rule.forEach("its unit kind and value type are fixed once defined")((c, l) => fixed(c.local(l.project, l.description.metric), l.description))
    )

  /** Local metrics made global (Make global): one definition, on a kind with global ids. */
  val promotion: Rules[(MetricCatalog, MetricName)] = Rules(
    Rule.that("it is not global already")((c, name) => c.global(name).isEmpty),
    Rule.forEach("its local metrics are defined alike (rename one in its code)") { (c, name) =>
      val same = c.locals.filter(_.name == name)
      Option.when(same.map(d => d.description.unitKind -> d.description.value).distinct.size > 1)(
        same.map(d => s"${d.project.getOrElse("")}: ${d.description.value} on ${d.description.unitKind}").mkString(", ")
      )
    },
    Rule.forEach("a global metric is measured on a kind with global ids (its events of several projects are about the same units)") { (c, name) =>
      c.locals.find(_.name == name).map(_.description.unitKind).filter(k => !c.kinds.get(k).exists(_.keyScope.contains(KeyScope.Global)))
        .map(k => s"$k's ids are each project's")
    }
  )

  /** A publication: invalid as published. */
  val publication: Rules[(MetricCatalog, Publication)] = Rules(
    Rule.forEach("a metric is published once")((_, p) =>
      p.metrics.groupBy(_.metric).collect { case (name, all) if all.distinct.size > 1 => s"$name, differently" }
    ),
    Rule.within[(MetricCatalog, Publication), (MetricCatalog, MetricDescription)]((c, p) => p.metrics.distinct.map(m => s"Metric ${m.metric}" -> (c -> m)))(measured),
    Rule.forEach("only defined metrics are published (strict: define it in the project's Metrics first)")((c, p) =>
      p.metrics.map(_.metric).distinct.filter(m => c.strict && c.global(m).isEmpty && c.local(p.project, m).isEmpty).map(_.value)
    )
  )

  /** A publication: conflicting with what the organization defined (409). */
  val publicationConflicts: Rules[(MetricCatalog, Publication)] = Rules(
    Rule.forEach("a metric is published as defined (rename it in the code, or fix the definition)")((c, p) =>
      p.metrics.distinct.flatMap { m =>
        c.global(m.metric).orElse(c.local(p.project, m.metric)).map(_.description)
          .filter(d => d.unitKind != m.unitKind || d.value != m.value)
          .map(d => s"${m.metric} is ${d.value} on ${d.unitKind}, not ${m.value} on ${m.unitKind}")
      }
    ),
    Rule.forEach("a global metric is published by its sources (Organization → Global metrics)")((c, p) =>
      p.metrics.map(_.metric).distinct.flatMap(m => c.global(m).filterNot(_.sources.contains(p.project)).map(g =>
        s"${p.project} is not a source of $m (${if g.sources.isEmpty then "none yet" else g.sources.mkString(", ")})"
      ))
    )
  )
