package org.bvakulenko.abff.backend

import zio.json.{DeriveJsonCodec, JsonCodec}

/** Whose keys a kind of context has: the same ids in every project of the organization (a user signed in everywhere),
  * or each project its own (a customer id of one product). Fixed when the kind is created: what the keys of a kind
  * join with depends on it. */
object KeyScope:
  val Global = "global"
  val Project = "project"
  val all: List[String] = List(Global, Project)

/** A kind of context of the organization, as defined in the UI: its name (as `ContextKind[T, "customer"]` has it in the
  * code), its key scope and what it is. Features, metrics and segments use only defined kinds. */
final case class ContextKindEntry(name: String, keyScope: String, description: String = "")

object ContextKindEntry:
  given JsonCodec[ContextKindEntry] = DeriveJsonCodec.gen

/** PUT /api/kinds/{name}: creates a kind, or edits its description (its key scope is fixed). */
final case class KindEdit(keyScope: String, description: String = "")

object KindEdit:
  given JsonCodec[KindEdit] = DeriveJsonCodec.gen

/** Where a kind is used in a project and environment: by how many features (published, still in the code), metrics
  * and segments. */
final case class KindUse(project: String, environment: String, features: Int, metrics: Int, segments: Int)

object KindUse:
  given JsonCodec[KindUse] = DeriveJsonCodec.gen

/** A kind for the UI: defined (with its key scope), or only in use: published before kinds were defined, it must be
  * defined before anything using it is published again. */
final case class KindView(name: String, defined: Boolean, keyScope: Option[String], description: String, usedBy: List[KindUse])

object KindView:
  given JsonCodec[KindView] = DeriveJsonCodec.gen
