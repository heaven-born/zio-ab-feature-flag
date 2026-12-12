package org.bvakulenko.abff.rules

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.any.DescribedAs
import io.github.iltotore.iron.constraint.string.Match
import io.github.iltotore.iron.zioJson.given
import zio.json.{DeriveJsonCodec, JsonCodec}

/** The name of a segment: a letter, then letters, digits, '_' and '-', up to 64 ("beta-testers"). */
type SegmentName = String :| DescribedAs[Match["[A-Za-z][A-Za-z0-9_-]{0,63}"], "a segment name: a letter, then letters, digits, '_' and '-', up to 64"]

object SegmentName:
  def apply(name: String): Either[String, SegmentName] = name.refineEither
  def unsafe(name: String): SegmentName = name.refineUnsafe

/** A named group of contexts of one kind, by the values of their key attribute: "beta testers" (customers
  * anna, bob...), "staff". Configured in the UI per project and environment and shared by the flags there.
  * A rule uses it as `segment "beta"`, which holds when the key attribute of kind `kind` is one of `values`. */
final case class Segment(name: SegmentName, kind: KindName, values: List[String], description: String = "") derives CanEqual

object Segment:
  given JsonCodec[Segment] = DeriveJsonCodec.gen

  /** The rules of a segment on its own (its name: its type). */
  val rules: Rules[Segment] = Rules(
    Rule.that("it has no empty values")(!_.values.exists(_.trim.isEmpty)),
    Rule.forEach("it lists a value once")(_.values.groupBy(identity).collect { case (v, same) if same.size > 1 => s"'$v'" })
  )

  /** The rules of a segment with the key its kind declares (none: the kind declares no key). */
  val rulesWith: Rules[(Option[KindKey], Segment)] = Rules(
    Rule.forEach("its kind declares a key (a segment lists keys)")((key, s) =>
      Option.when(key.isEmpty)(s"${s.kind} declares none: declare it in Organization → Contexts")
    ),
    Rule.forEach("its values are keys of that type")((key, s) =>
      key.flatMap(k => KindKey.misfits(k.`type`.field, s.values).map(m => s"$m: the keys of ${s.kind} are ${k.`type`} (${k.name})"))
    )
  )

  def check(segment: Segment, key: Option[KindKey]): List[String] =
    rules.check(segment) ++ rulesWith.check(key -> segment)

/** What the server streams to the SDKs of a project in an environment: its flags and every segment there. */
final case class FlagSnapshot(flags: List[FlagConfig], segments: List[Segment]) derives CanEqual

object FlagSnapshot:
  given JsonCodec[FlagSnapshot] = DeriveJsonCodec.gen
