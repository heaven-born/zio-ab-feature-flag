package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A named group of contexts of one kind, by the values of their key attribute: "beta testers" (customers
  * anna, bob...), "staff". Configured in the UI per project and environment and shared by the flags there.
  * A rule uses it as `segment "beta"`, which holds when the key attribute of kind `kind` is one of `values`. */
final case class Segment(name: String, kind: KindName, values: List[String], description: String = "") derives CanEqual

object Segment:
  given JsonCodec[Segment] = DeriveJsonCodec.gen

  private val Name = "[A-Za-z][A-Za-z0-9_-]{0,63}".r

  def check(segment: Segment): List[String] =
    List(
      Option.unless(Name.matches(segment.name))(s"'${segment.name}' is not a valid segment name: letters, digits, '_' and '-'"),
      Option.when(segment.values.exists(_.trim.isEmpty))("Empty values"),
      Option.when(segment.values.distinct.size != segment.values.size)("Duplicate values")
    ).flatten

  /** As `check`, and against the key its kind declares (none: a segment of it is refused, it lists keys): its values
    * must be keys of that type. */
  def check(segment: Segment, key: Option[KindKey]): List[String] =
    check(segment) ++ (key match
      case None    => List(s"${segment.kind} declares no key: a segment lists keys, declare it in Organization → Contexts")
      case Some(k) => KindKey.misfits(k.`type`.field, segment.values).map(m => s"$m: the keys of ${segment.kind} are ${k.`type`} (${k.name})").toList
    )

/** What the server streams to the SDKs of a project in an environment: its flags and every segment there. */
final case class FlagSnapshot(flags: List[FlagConfig], segments: List[Segment]) derives CanEqual

object FlagSnapshot:
  given JsonCodec[FlagSnapshot] = DeriveJsonCodec.gen
