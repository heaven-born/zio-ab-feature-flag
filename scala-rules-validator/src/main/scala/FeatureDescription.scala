package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A field as a rule author (UI, server) sees it: referenced in rules as `kind.name`, or as `name` when unambiguous.
  * `type`: its FieldType (in JSON its name: int, double, string, date, list[...]).
  * `key` marks the key attribute of its kind: a stable id of the entity (at most one per kind), which a UI
  * highlights and percentage rollouts bucket by. */
final case class FieldDescriptor(kind: KindName, name: String, `type`: FieldType, key: Boolean = false) derives CanEqual:
  def qualifiedName: String = FieldDescriptor.qualified(kind.value, name)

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
final case class FeatureDescription(feature: FeatureName, variation: VariationDescription, fields: List[FieldDescriptor]) derives CanEqual

object FeatureDescription:
  given JsonCodec[FeatureDescription] = DeriveJsonCodec.gen

  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r

  /** What a server checks of a description it is given (the SDK's are right by construction; other clients'
    * may not be): an enum has distinct values, others none; the fallback is a value of the variation type; fields
    * have valid names and types, each once. */
  def check(f: FeatureDescription): List[String] =
    val what = f.feature.value
    val v = f.variation
    val enumErrors =
      if v.`type` == VariationTypeName.EnumType then
        Option.when(v.values.isEmpty)(s"$what: an enum without values").toList ++
          Option.when(v.values.distinct.size != v.values.size)(s"$what: the enum has a value twice").toList ++
          v.values.filterNot(Identifier.matches).map(x => s"$what: '$x' is not an enum value (an identifier)")
      else Option.when(v.values.nonEmpty)(s"$what: only an enum has values").toList
    val fallbackErrors = VariationTypeName.fits(v.`type`, v.fallback, v.values).left.toOption
      .map(e => s"$what: its fallback ${v.fallback} is not a ${v.`type`} value: $e").toList
    val fieldErrors = f.fields.flatMap { x =>
        Option.unless(Identifier.matches(x.name))(s"$what: '${x.name}' is not an attribute name").toList ++
        Option.when(x.key && KindKey.Type.of(x.`type`).isEmpty)(
          s"$what: ${x.qualifiedName} is a key, so string or int, not ${x.`type`}"
        ).toList
    } ++ f.fields.groupBy(x => x.kind -> x.name).collect {
      case ((kind, name), same) if same.size > 1 => s"$what: field ${FieldDescriptor.qualified(kind.value, name)} is described twice"
    }
    enumErrors ++ fallbackErrors ++ fieldErrors

/** The type of a field: int, double, string, date (java.time.LocalDate, its literals strings as "2025-01-31"), or a
  * list of one of them. In JSON its name: "int", "list[string]". */
enum FieldType derives CanEqual:
  case IntType, DoubleType, StringType, DateType
  case ListOf(element: FieldType)

  def name: String = this match
    case IntType           => "int"
    case DoubleType        => "double"
    case StringType        => "string"
    case DateType          => "date"
    case ListOf(element)   => s"list[${element.name}]"

  override def toString: String = name

object FieldType:

  def parse(name: String): Either[String, FieldType] = name match
    case "int"    => Right(IntType)
    case "double" => Right(DoubleType)
    case "string" => Right(StringType)
    case "date"   => Right(DateType)
    case list if list.startsWith("list[") && list.endsWith("]") =>
      parse(list.stripPrefix("list[").stripSuffix("]")).map(ListOf(_))
    case other => Left(s"Unknown field type '$other': int, double, string, date or list[...]")

  given JsonCodec[FieldType] = JsonCodec.string.transformOrFail(parse, _.name)

  def isList(fieldType: FieldType): Boolean = fieldType match
    case ListOf(_) => true
    case _         => false

  def elementOf(listType: FieldType): FieldType = listType match
    case ListOf(element) => element
    case other           => other

  def listOf(element: FieldType): FieldType = ListOf(element)

  /** The literal as a value of the type: an int literal also fits a double field (as a double). */
  def literal(fieldType: FieldType, value: Literal): Either[String, Literal] =
    (fieldType, value) match
      case (IntType, int: Literal.IntValue)                => Right(int)
      case (IntType, _)                                    => Left("Expected Int")
      case (DoubleType, Literal.IntValue(int))             => Right(Literal.DoubleValue(int.toDouble))
      case (DoubleType, double: Literal.DoubleValue)       => Right(double)
      case (DoubleType, _)                                 => Left("Expected Double")
      case (StringType, string: Literal.StringValue)       => Right(string)
      case (StringType, _)                                 => Left("Expected String")
      case (DateType, Literal.StringValue(text))           =>
        scala.util.Try(java.time.LocalDate.parse(text)).toOption.map(Literal.DateValue(_))
          .toRight(s"Expected a date as \"2025-01-31\", got \"$text\"")
      case (DateType, date: Literal.DateValue)             => Right(date)
      case (DateType, _)                                   => Left("Expected a date as \"2025-01-31\"")
      case (ListOf(_), _)                                  => Left("a list cannot be compared with a value: use contains")
