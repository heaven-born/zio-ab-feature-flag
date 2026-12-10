package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A named group of contexts of one kind, by the values of their key attribute: "beta testers" (customers
  * anna, bob...), "staff". Configured in the UI per environment and shared by the flags of every service there.
  * A rule uses it as `segment "beta"`, which holds when the key attribute of kind `kind` is one of `values`. */
final case class Segment(name: String, kind: String, values: List[String], description: String = "")

object Segment:
  given JsonCodec[Segment] = DeriveJsonCodec.gen

  private val Name = "[A-Za-z][A-Za-z0-9_-]{0,63}".r

  def check(segment: Segment): List[String] =
    List(
      Option.unless(Name.matches(segment.name))(s"'${segment.name}' is not a valid segment name: letters, digits, '_' and '-'"),
      Option.when(segment.kind.trim.isEmpty)("A segment needs the kind of context it groups"),
      Option.when(segment.values.exists(_.trim.isEmpty))("Empty values"),
      Option.when(segment.values.distinct.size != segment.values.size)("Duplicate values")
    ).flatten

/** What the server streams to the SDK of a service in an environment: its flags and every segment there. */
final case class FlagSnapshot(flags: List[FlagConfig], segments: List[Segment])

object FlagSnapshot:
  given JsonCodec[FlagSnapshot] = DeriveJsonCodec.gen
