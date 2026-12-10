package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A field as a rule author (UI, server) sees it: referenced in rules as `kind.name`, or as `name` when unambiguous.
  * `type` is one of the FieldType names: int, double, string, list[...].
  * `key` marks the key attribute of its kind: a stable id of the entity (at most one per kind), which a UI
  * highlights and percentage rollouts bucket by. */
final case class FieldDescriptor(kind: String, name: String, `type`: String, key: Boolean = false):
  def qualifiedName: String = FieldDescriptor.qualified(kind, name)

object FieldDescriptor:

  given JsonCodec[FieldDescriptor] = DeriveJsonCodec.gen

  def qualified(kind: String, name: String): String = s"$kind.$name"

  /** Name resolution of rules, as in SQL: `kind.name` always; a bare `name` when exactly one kind has it. */
  def resolve[T](reference: String, fields: List[T])(kindOf: T => String, nameOf: T => String): Either[String, T] =
    reference.split('.') match
      case Array(kind, name) =>
        fields.find(f => kindOf(f) == kind && nameOf(f) == name).toRight(s"Unknown field '$reference'")
      case Array(name) =>
        fields.filter(f => nameOf(f) == name) match
          case List(single) => Right(single)
          case Nil          => Left(s"Unknown field '$reference'")
          case several =>
            Left(
              s"Ambiguous field '$reference', qualify it with its kind: " +
                several.map(f => qualified(kindOf(f), nameOf(f))).mkString(", ")
            )
      case _ =>
        Left(s"Invalid field reference '$reference'")

/** One feature case for a server and UI: its variations, and every field its rules may use
  * (the feature's own fields and those of the ambient context). */
final case class FeatureDescription(feature: String, variation: VariationDescription, fields: List[FieldDescriptor])

object FeatureDescription:
  given JsonCodec[FeatureDescription] = DeriveJsonCodec.gen

/** The field type names of FieldDescriptor.`type`, and which literals fit them. */
object FieldType:

  val IntType = "int"
  val DoubleType = "double"
  val StringType = "string"

  def listOf(element: String): String = s"list[$element]"

  /** The literal as a value of the type: an int literal also fits a double field (as a double). */
  def literal(fieldType: String, value: Literal): Either[String, Literal] =
    (fieldType, value) match
      case (IntType, int: Literal.IntValue)                => Right(int)
      case (IntType, _)                                    => Left("Expected Int")
      case (DoubleType, Literal.IntValue(int))             => Right(Literal.DoubleValue(int.toDouble))
      case (DoubleType, double: Literal.DoubleValue)       => Right(double)
      case (DoubleType, _)                                 => Left("Expected Double")
      case (StringType, string: Literal.StringValue)       => Right(string)
      case (StringType, _)                                 => Left("Expected String")
      case (list, _) if list.startsWith("list[")           =>
        Left("a list cannot be compared with a value: lists support no operators")
      case (other, _)                                      => Left(s"Unknown field type '$other'")
