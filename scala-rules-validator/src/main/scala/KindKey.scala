package org.bvakulenko.abff.rules

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.any.DescribedAs
import io.github.iltotore.iron.constraint.string.Match
import io.github.iltotore.iron.zioJson.given
import zio.json.{DeriveJsonCodec, JsonCodec}

/** The name of an attribute: an identifier ("id", "plan_tier"). */
type AttributeName = String :| DescribedAs[Match["[A-Za-z_][A-Za-z0-9_]*"], "an attribute name: letters, digits and '_', not first a digit"]

object AttributeName:
  def apply(name: String): Either[String, AttributeName] = name.refineEither
  def unsafe(name: String): AttributeName = name.refineUnsafe

/** The key attribute a kind of context declares (Organization → Contexts): its name and type, the same in every
  * feature that has it ("customer" → `id: string`). Segments and individual targets list values of it; features may
  * only mark this attribute as the key of the kind. Without it, the key of a kind would be whatever each feature says,
  * and a segment's values could not be checked. */
final case class KindKey(name: AttributeName, `type`: KindKey.Type) derives CanEqual:
  override def toString: String = s"$name (${`type`})"

object KindKey:

  /** The types a key may have (as `Key(...)` in the SDK allows): string or int. In JSON its name. */
  enum Type(val field: FieldType) derives CanEqual:
    case StringType extends Type(FieldType.StringType)
    case IntType extends Type(FieldType.IntType)
    override def toString: String = field.name

  object Type:
    /** The key type of a field type, if a key may have it. */
    def of(field: FieldType): Option[Type] = values.find(_.field == field)
    given JsonCodec[Type] = JsonCodec.string.transformOrFail(
      name => FieldType.parse(name).toOption.flatMap(of).toRight(s"A key is string or int, not '$name'"),
      _.field.name
    )

  given JsonCodec[KindKey] = DeriveJsonCodec.gen

  private val IntValue = "-?[0-9]+".r

  /** Whether a value, as segments and targets write it (an int as "42"), is one of a key of type `keyType`. */
  def fits(keyType: FieldType, value: String): Boolean =
    keyType != FieldType.IntType || (IntValue.matches(value) && value.length <= 19)

  /** The values that are not keys of that type: "'abc', 'x' are not int". */
  def misfits(keyType: FieldType, values: Iterable[String]): Option[String] =
    val bad = values.filterNot(fits(keyType, _)).toList
    Option.when(bad.nonEmpty)(s"${bad.take(5).map(v => s"'$v'").mkString(", ")}${if bad.size > 5 then s" and ${bad.size - 5} more" else ""} ${if bad.size == 1 then "is" else "are"} not $keyType")
