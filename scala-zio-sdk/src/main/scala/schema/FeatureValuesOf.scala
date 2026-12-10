package org.bvakulenko.zio.abff
package schema

import scala.quoted.*

/** Reads the context values of a checked value G of a feature over A, keyed by qualified name (`kind.name`).
  * It may return more values than a union context uses; the extra ones are ignored. */
trait FeatureValuesOf[F[_], A, G <: A]:
  def values(gate: G): List[(String, Any)]

/** A plain type or a union member: every attribute of G. */
final class SingleFeatureValuesOf[F[_], A, G <: A](
  attributes: ContextKind[G, ?]
) extends FeatureValuesOf[F, A, G]:

  private val getters: List[(String, G => Any)] =
    attributes.fields.toList.map((name, call) => FieldDescriptor.qualified(attributes.kind, name) -> call.function)

  def values(gate: G): List[(String, Any)] =
    getters.map((name, get) => name -> get(gate))

/** A tuple: every attribute of every element, each read from its element. */
final class TupleFeatureValuesOf[F[_], A, G <: A](
  elementAttributes: List[ContextKind[?, ?]]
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

  /** How `check` reads a gate G of a feature over A. A is a case type of F (FeatureCaseInfo checked it), and the
    * kinds of A against the ambient context are checked by FeatureSchemas, so only the gate is looked at here. */
  inline def derived[F[_], A, G <: A]: FeatureValuesOf[F, A, G] =
    ${ derivedImpl[F, A, G] }

  private def derivedImpl[F[_] : Type, A: Type, G <: A : Type](
                                                 using Quotes
                                               ): Expr[FeatureValuesOf[F, A, G]] =

    import quotes.reflect.*

    def short(t: TypeRepr): String = MacroTypes.short(t)

    val target = TypeRepr.of[A].dealias

    if target <:< TypeRepr.of[Tuple] then
      val elements = MacroTypes.tupleElements(target).getOrElse {
        report.errorAndAbort(s"Cannot read tuple elements of ${target.show}")
      }
      val attributes = Expr.ofList(elements.map(MacroTypes.contextKind(_)))
      '{ TupleFeatureValuesOf[F, A, G]($attributes) }
    else
      val gate = TypeRepr.of[G].dealias
      val members = MacroTypes.unionMembers(target)
      gate match
        case OrType(_, _) =>
          report.errorAndAbort(
            s"""check needs a value of one concrete type, but got a value of the union type ${short(gate)}.
               |Attributes are declared per type, so narrow the value first (e.g. with a match) to one of: ${members.map(short).mkString(", ")}""".stripMargin
          )
        case _ => ()
      // The value is read as the member of the feature's type it belongs to: a subtype's own ContextKind is not used.
      val member = members.filter(m => gate <:< m) match
        case List(single) => single
        case Nil          => report.errorAndAbort(s"${short(gate)} is not a member of ${short(target)}")
        case several =>
          report.errorAndAbort(
            s"${short(gate)} is a subtype of several members of ${short(target)}: ${several.map(short).mkString(", ")}; narrow it to one of them"
          )
      val attributes = MacroTypes.contextKind(member)
      // G <: member, so the member's attributes read a G
      '{ SingleFeatureValuesOf[F, A, G]($attributes.asInstanceOf[ContextKind[G, ?]]) }
