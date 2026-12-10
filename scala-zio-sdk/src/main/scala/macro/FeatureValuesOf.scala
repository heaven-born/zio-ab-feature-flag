package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*

/** Reads the context values of a checked value G of a feature over A, keyed by qualified name (`kind.name`).
  * It may return more values than a union context uses; the extra ones are ignored. */
trait FeatureValuesOf[F[_], A, G <: A]:
  def values(gate: G): List[(String, Any)]

/** A plain type or a union member: every attribute of G. */
final class SingleFeatureValuesOf[F[_], A, G <: A](
  attributes: FeatureAttributes[G, ?]
) extends FeatureValuesOf[F, A, G]:

  private val getters: List[(String, G => Any)] =
    attributes.fields.toList.map((name, call) => FieldDescriptor.qualified(attributes.kind, name) -> call.function)

  def values(gate: G): List[(String, Any)] =
    getters.map((name, get) => name -> get(gate))

/** A tuple: every attribute of every element, each read from its element. */
final class TupleFeatureValuesOf[F[_], A, G <: A](
  elementAttributes: List[FeatureAttributes[?, ?]]
) extends FeatureValuesOf[F, A, G]:

  private val getters: List[(String, scala.Product => Any)] =
    elementAttributes.zipWithIndex.flatMap { (attributes, index) =>
      attributes.fields.toList.map { (name, call) =>
        val get = call.function.asInstanceOf[Any => Any]
        FieldDescriptor.qualified(attributes.kind, name) ->
          ((tuple: scala.Product) => get(tuple.productElement(index)))
      }
    }

  def values(gate: G): List[(String, Any)] =
    gate match
      case tuple: scala.Product =>
        getters.map((name, get) => name -> get(tuple))
      case other =>
        throw new IllegalArgumentException(s"Expected a tuple, got: $other")


object FeatureValuesOf:

  /** For `check` of a service with context C: also fails compilation when a kind of the feature is C's kind. */
  inline def derived[F[_], A, G <: A, C]: FeatureValuesOf[F, A, G] =
    ${ derivedImpl[F, A, G, C] }

  private def derivedImpl[F[_] : Type, A: Type, G <: A : Type, C: Type](
                                                 using Quotes
                                               ): Expr[FeatureValuesOf[F, A, G]] =

    import quotes.reflect.*

    def short(t: TypeRepr): String = t.show(using Printer.TypeReprShortCode)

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

    val contextType = TypeRepr.of[C]
    val contextKind = MacroTypes.kindOf(
      Expr.summon[FeatureAttributes[C, ?]].getOrElse {
        report.errorAndAbort(
          s"""Missing given FeatureAttributes[${short(contextType)}, ?] for the service context.
             |Its attributes can be used in the rules of every feature.""".stripMargin
        )
      },
      contextType
    )

    def checkKind(owner: TypeRepr, attributes: Expr[FeatureAttributes[?, ?]]): Unit =
      if MacroTypes.kindOf(attributes, owner) == contextKind then
        report.errorAndAbort(
          s"""${short(owner)} has the attribute kind "$contextKind" of the service context ${short(contextType)}.
             |A feature context and the service context need different kinds.""".stripMargin
        )

    if target <:< TypeRepr.of[Tuple] then
      val elements = MacroTypes.tupleElements(target).getOrElse {
        report.errorAndAbort(s"Cannot read tuple elements of ${target.show}")
      }
      elements.foreach(e => checkKind(e, MacroTypes.summonAttributes(e)))
      val attributes = MacroTypes.tupleAttributes(elements)
      '{ TupleFeatureValuesOf[F, A, G]($attributes) }
    else
      val attributes =
        Expr.summon[FeatureAttributes[G, ?]].getOrElse {
          val gate = TypeRepr.of[G].dealias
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
      checkKind(TypeRepr.of[G], attributes)
      '{ SingleFeatureValuesOf[F, A, G]($attributes) }
