package org.bvakulenko.zio.abff
package `macro`
import scala.quoted.*

import asm.{ContextBuilder, ContextSchema}

case class FeatureSchema[F[_], A](
                                   name: String,
                                   schema: ContextSchema
                                 )

trait ContextSchemas[F[_]]:
  def all: List[FeatureSchema[F, ?]]

trait FeatureSchemaOf[F[_], A, G<:A]:
  def schema: ContextSchema
  def create(gate: G): AnyRef

/** Context of a feature whose type is a plain type or a union member: field `kind.name` comes from G's attribute `name`. */
final class SingleFeatureSchemaOf[F[_], A, G <: A](
  val schema: ContextSchema,
  attributes: FeatureAttributes[G, ?]
) extends FeatureSchemaOf[F, A, G]:

  private val getters: List[(String, G => Any)] =
    schema.fields.map { field =>
      val name = field.name.stripPrefix(attributes.kind + ".")
      field.name -> attributes.fields.getOrElse(
        name,
        throw new IllegalStateException(s"${attributes.kind} attributes have no field $name")
      ).function
    }

  def create(gate: G): AnyRef =
    schema.create(getters.map((name, get) => name -> get(gate))*)

/** Context of a feature whose type is a tuple: field `kind.name` is read from the element of that kind. */
final class TupleFeatureSchemaOf[F[_], A, G <: A](
  val schema: ContextSchema,
  elementAttributes: List[FeatureAttributes[?, ?]]
) extends FeatureSchemaOf[F, A, G]:

  private val byName: Map[String, scala.Product => Any] =
    elementAttributes.zipWithIndex.flatMap { (attributes, index) =>
      attributes.fields.map { (name, call) =>
        val get = call.function.asInstanceOf[Any => Any]
        FeatureAttributes.qualified(attributes.kind, name) ->
          ((tuple: scala.Product) => get(tuple.productElement(index)))
      }
    }.toMap

  private val getters: List[(String, scala.Product => Any)] =
    schema.fields.map { field =>
      field.name -> byName.getOrElse(
        field.name,
        throw new IllegalStateException(s"No tuple element provides field ${field.name}")
      )
    }

  def create(gate: G): AnyRef =
    gate match
      case tuple: scala.Product =>
        schema.create(getters.map((name, get) => name -> get(tuple))*)
      case other =>
        throw new IllegalArgumentException(s"Expected a tuple, got: $other")


object ContextSchemaBuilder:

  /** Context of one type, or of a union of types of one kind: the attributes common to all of them, as `kind.name`. */
  def build(attributes: List[FeatureAttributes[?,?]]): ContextSchema =

    require(attributes.nonEmpty, "No attributes to build a context from")

    val kinds = attributes.map(_.kind).distinct
    if kinds.size > 1 then
      throw new RuntimeException(s"Union members have different attribute kinds: ${kinds.mkString(", ")}")
    val kind = kinds.head

    val commonNames =
      attributes
        .map(_.fields.keySet)
        .reduce(_ intersect _)

    if attributes.size > 1 && commonNames.isEmpty then
      throw new RuntimeException(s"Union members of kind '$kind' have no common attributes")

    val differentTypes = commonNames.toList.sorted.flatMap { name =>
      val types = attributes.map(_.fields(name).tpe.runtimeClass.getSimpleName).distinct
      Option.when(types.size > 1)(s"$kind.$name: ${types.mkString(" vs ")}")
    }

    if differentTypes.nonEmpty then
      throw new RuntimeException(
        s"Union members declare common attributes with different types: ${differentTypes.mkString("; ")}"
      )

    val builder = ContextBuilder()

    // keep the declaration order of the first member
    attributes.head.fields.foreach { (name, call) =>
      if commonNames.contains(name) then
        builder.addField(FeatureAttributes.qualified(kind, name), call.tpe)
    }

    builder.build()

  /** Tuple context: all fields of all elements, each qualified by its element's kind (`user.name`). */
  def buildTuple(elements: List[FeatureAttributes[?,?]]): ContextSchema =

    val clashing =
      elements
        .groupBy(_.kind)
        .collect { case (kind, sharing) if sharing.size > 1 => kind }

    if clashing.nonEmpty then
      throw new RuntimeException(
        s"Tuple elements share attribute kinds: ${clashing.mkString(", ")}"
      )

    val builder = ContextBuilder()

    elements.foreach { attributes =>
      attributes.fields.foreach { (name, call) =>
        builder.addField(FeatureAttributes.qualified(attributes.kind, name), call.tpe)
      }
    }

    builder.build()


object ContextSchemas:

  def schemaOf[F[_]](schemas: ContextSchemas[F], caseName: String): ContextSchema =
    schemas.all
      .find(_.name == caseName)
      .map(_.schema)
      .getOrElse {
        throw new IllegalStateException(s"Schema not found: $caseName")
      }

  inline def derived[F[_]]: ContextSchemas[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F[_]: Type](
                                       using Quotes
                                     ): Expr[ContextSchemas[F]] =

    import quotes.reflect.*

    val fSymbol = TypeRepr.of[F].typeSymbol

    val cases = fSymbol.children

    if cases.isEmpty then
      report.errorAndAbort(
        s"${fSymbol.name} has no cases"
      )

    val entries: List[Expr[FeatureSchema[F, ?]]] =
      cases.map { child =>

        val parentType =
          child.typeRef.baseType(fSymbol)

        val argument = parentType match
          case AppliedType(_, List(arg)) =>
            arg.dealias

          case other =>
            report.errorAndAbort(
              s"Cannot extract type argument from ${other.show}"
            )

        argument.asType match
          case '[a] if argument <:< TypeRepr.of[Tuple] =>

            val elements = MacroTypes.tupleElements(argument).getOrElse {
              report.errorAndAbort(s"Cannot read tuple elements of ${argument.show}")
            }

            val attributes = MacroTypes.tupleAttributes(elements)

            '{
              FeatureSchema[F, a](
                ${Expr(child.name)},
                ContextSchemaBuilder.buildTuple($attributes)
              ): FeatureSchema[F, ?]
            }

          case '[a] =>

            val attributes = MacroTypes.unionAttributes(argument)

            '{
              FeatureSchema[F, a](
                ${Expr(child.name)},
                ContextSchemaBuilder.build($attributes)
              ): FeatureSchema[F, ?]
            }
      }

    val all0 = Expr.ofList(entries)

    '{
      new ContextSchemas[F]:
        val all: List[FeatureSchema[F, ?]] = $all0
    }


object FeatureSchemaOf:

  inline given derived[F[_], A, G<:A]: FeatureSchemaOf[F, A, G] =
    ${ derivedImpl[F, A, G] }

  private def derivedImpl[F[_] : Type, A: Type, G <: A : Type](
                                                 using Quotes
                                               ): Expr[FeatureSchemaOf[F, A, G]] =

    import quotes.reflect.*

    val fSymbol = TypeRepr.of[F].typeSymbol
    val target = TypeRepr.of[A].dealias

    val matchingCases =
      fSymbol.children.filter { child =>
        child.typeRef.baseType(fSymbol) match
          case AppliedType(_, List(arg)) =>
            arg.dealias =:= target

          case _ =>
            false
      }

    if matchingCases.isEmpty then
      report.errorAndAbort(
        s"${target.show} is not a case type of ${fSymbol.name}"
      )

    if matchingCases.size > 1 then
      report.errorAndAbort(
        s"Multiple cases of ${fSymbol.name} have type ${target.show}"
      )

    val caseName = Expr(matchingCases.head.name)

    val schemas =
      Expr.summon[ContextSchemas[F]].getOrElse {
        report.errorAndAbort(
          s"Missing ContextSchemas[${fSymbol.name}]"
        )
      }

    val schema = '{ ContextSchemas.schemaOf($schemas, $caseName) }

    if target <:< TypeRepr.of[Tuple] then
      val elements = MacroTypes.tupleElements(target).getOrElse {
        report.errorAndAbort(s"Cannot read tuple elements of ${target.show}")
      }
      val attributes = MacroTypes.tupleAttributes(elements)
      '{ TupleFeatureSchemaOf[F, A, G]($schema, $attributes) }
    else
      val attributes =
        Expr.summon[FeatureAttributes[G, ?]].getOrElse {
          val gate = TypeRepr.of[G].dealias
          def short(t: TypeRepr): String = t.show(using Printer.TypeReprShortCode)
          def members(t: TypeRepr): List[TypeRepr] = t.dealias match
            case OrType(left, right) => members(left) ++ members(right)
            case other               => List(other)
          gate match
            case OrType(_, _) =>
              report.errorAndAbort(
                s"""check needs a value of one concrete type, but got a value of the union type ${short(gate)}.
                   |Attributes are declared per type, so narrow the value first (e.g. with a match) to one of: ${members(gate).map(short).mkString(", ")}""".stripMargin
              )
            case _ =>
              report.errorAndAbort(
                s"""Missing given FeatureAttributes[${short(gate)}, ?].
                   |Declare one, e.g.: given FeatureAttributes[${short(gate)}, "kind"] = FeatureAttributes("field" -> Call(_.field))""".stripMargin
              )
        }
      '{ SingleFeatureSchemaOf[F, A, G]($schema, $attributes) }
