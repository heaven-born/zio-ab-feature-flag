package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{KindKey, KindName, Rule, Rules, Segment}
import zio.json.{DeriveJsonCodec, JsonCodec}

/** Whose keys a kind of context has: the same ids in every project of the organization (a user signed in everywhere),
  * or each project its own (a customer id of one product). Fixed when the kind is created: what the keys of a kind
  * join with depends on it. */
enum KeyScope derives CanEqual:
  case Global, Project
  def name: String = toString.toLowerCase

object KeyScope:
  def parse(name: String): Either[String, KeyScope] =
    values.find(_.name == name).toRight(s"The key scope is global or project, not '$name'")
  given JsonCodec[KeyScope] = JsonCodec.string.transformOrFail(parse, _.name)

/** A kind of context of the organization, as defined in the UI: its name (as `ContextKind[T, "customer"]` has it in the
  * code), its key scope and what it is. Features, metrics and segments use only defined kinds. */
final case class ContextKindEntry(name: KindName, keyScope: KeyScope, description: String = "", key: Option[KindKey] = None) derives CanEqual

object ContextKindEntry:
  given JsonCodec[ContextKindEntry] = DeriveJsonCodec.gen

/** PUT /api/kinds/{name}: creates a kind, or edits its description and key (its key scope is fixed). */
final case class KindEdit(keyScope: KeyScope, description: String = "", key: Option[KindKey] = None) derives CanEqual

object KindEdit:
  given JsonCodec[KindEdit] = DeriveJsonCodec.gen

  /** What an edit is checked with: the kind as defined (none: a new one), the segments of it (project, environment,
    * segment) and the metrics measured on it. */
  final case class Context(existing: Option[ContextKindEntry], segments: List[(String, String, Segment)], metrics: List[String])

  val rulesWith: Rules[(Context, KindEdit)] = Rules(
    Rule.forEach("its key scope is fixed once created (what its keys join with depends on it)")((c, e) =>
      c.existing.filter(_.keyScope != e.keyScope).map(k => s"it is ${k.keyScope.name}")
    ),
    Rule.forEach("its segments list keys of its type (fix them first)")((c, e) =>
      e.key.toList.flatMap(k => c.segments.flatMap((p, env, s) => KindKey.misfits(k.`type`.field, s.values).map(m => s"segment ${s.name} ($p, $env): $m")))
    ),
    Rule.forEach("its key stays while metrics are measured on it (they identify units by it)")((c, e) =>
      Option.when(e.key.isEmpty && c.existing.flatMap(_.key).nonEmpty && c.metrics.nonEmpty)(c.metrics.mkString(", "))
    ),
    Rule.forEach("its key stays while segments list keys of it")((c, e) =>
      Option.when(e.key.isEmpty && c.existing.flatMap(_.key).nonEmpty && c.segments.nonEmpty)(c.segments.map((p, env, s) => s"${s.name} in $p, $env").mkString("; "))
    )
  )

/** Where a kind is used in a project and environment: by how many features (published, still in the code), metrics
  * and segments. */
final case class KindUse(project: String, environment: String, features: Int, metrics: Int, segments: Int) derives CanEqual

object KindUse:
  given JsonCodec[KindUse] = DeriveJsonCodec.gen

/** A kind for the UI: defined (with its key scope), or only in use: published before kinds were defined, it must be
  * defined before anything using it is published again. */
final case class KindView(
  name: KindName,
  defined: Boolean,
  keyScope: Option[KeyScope],
  description: String,
  usedBy: List[KindUse],
  key: Option[KindKey] = None,
  keysInUse: List[KindKeyUse] = Nil
) derives CanEqual

/** A key attribute published features mark for a kind: in how many features (not removed), of which projects. Any
  * other than the kind's declared key is a conflict, to fix in the code (its next publication is refused). */
final case class KindKeyUse(key: KindKey, features: Int, projects: List[String]) derives CanEqual

object KindKeyUse:
  given JsonCodec[KindKeyUse] = DeriveJsonCodec.gen

object KindView:
  given JsonCodec[KindView] = DeriveJsonCodec.gen
